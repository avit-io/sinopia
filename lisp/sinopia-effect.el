;;; sinopia-effect.el --- A script is a plan, and one place does it  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A script reads, computes, and changes the world: files, processes, what it prints.  Here it
;; is a function from its input (the arguments, the directory) to a plan, and a plan is a value:
;; a list of effects, the constructors of the sum `sinopia-effect'.  Nothing has happened yet.
;; `sinopia-effect-perform' is the function that touches the world.
;;
;; What a plan means is said without the world: `sinopia-effect-denote', on files that are an
;; alist and on commands whose answers are given.  The law of `sinopia-effect-perform' is that
;; it does to the disk what the meaning does to the alist.  So a script is tested on values,
;; and the effect is tested once, for every script there will be.
;;
;; An effect that reads (`read', `ask', `run') carries a function: from the result of the
;; reading to the plan that goes on.  A command is the list of its arguments, never a string
;; for a shell.  One that exits with a code that is not zero gives (err (exit CODE OUTPUT
;; ERROR)).  It is asked (`ask') if it only reads, and run (`run') if it may change something:
;; nobody can check that, so it is said, once, where the command is written.  What a command
;; says on its standard error is the story: who watches sees it as it comes, and the plan has
;; it in the answer.  A command run live (`live') is watched whole: what it prints on its output
;; is the story too.  The standard output of a plan is only what it says with `out': its
;; values; the rest is the story, on the standard error.
;;
;; A person is asked (`prompt') as a file is read: it is a reading, and changes nothing.
;;
;; Inside Emacs a plan must not stop Emacs while a command runs: `sinopia-effect-perform-later'
;; does it without waiting, and gives its answer to a function when it is over.  So the world
;; is touched in two functions, not in one; the law of the second is that of the first: it does
;; to the disk what the meaning does to the alist.
;;
;; Since what changes the world is known by its constructor, a plan can be made into one that
;; changes nothing: `sinopia-effect-dry' says the first change instead of making it,
;; `sinopia-effect-reading' refuses it, and `sinopia-effect-predict' takes every change as
;; made, to say what the plan would print.  All are functions from a plan to a plan.
;;
;; The standard input is read as a file, at the path `sinopia-effect-stdin', and only by the
;; script that asks for it.
;;
;; A script is a file that starts with these two lines, and is run by bin/giornata:
;;   #!/usr/bin/env giornata
;;   ;;; -*- lexical-binding: t -*-
;; and that ends with (sinopia-script-main #'its-plan).  Its tests load it with
;; `sinopia-script-load', which does not run it.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)

;;;; The sum

;; The fields of an effect are of their types, each a card: who leaves the sum asks them, and
;; refuses (write "a" 3) as it refuses (sing "la").  Who enters is asked nothing, as ever.

(defun sinopia-effect--command-p (value)
  "Whether VALUE is a command.
It is a list of texts, the arguments; (input SECRET ARGV), fed with a secret;
or (told STREAMS COMMAND), with some of out and err: see `sinopia-effect-told'."
  (let ((argv-p (lambda (value) (and (proper-list-p value) (seq-every-p #'stringp value)))))
    (pcase value
      (`(told ,streams ,command)
       (and (proper-list-p streams)
            (seq-every-p (lambda (stream) (memq stream '(out err))) streams)
            (sinopia-effect--command-p command)))
      (`(input ,secret ,argv) (and (sinopia-secret-p secret) (funcall argv-p argv)))
      (_ (funcall argv-p value)))))

(defconst sinopia-effect--text
  (sinopia-card-of 'sinopia-effect-text #'stringp (sinopia-gen-string))
  "What an effect prints, writes or asks: a text.")

(defconst sinopia-effect--path
  (sinopia-card-of 'sinopia-effect-path #'stringp (sinopia-gen-string "ab/."))
  "The path of a file: a text.")

(defconst sinopia-effect--then
  (sinopia-card-of 'sinopia-effect-then #'functionp (sinopia-gen-element (list #'ignore #'list)))
  "What an effect goes on with: a function, from its answer to a plan.")

(defconst sinopia-effect--command
  (sinopia-card-of
   'sinopia-effect-command #'sinopia-effect--command-p
   (sinopia-gen-map
    (pcase-lambda (`(,argv ,how))
      (pcase-exhaustive how
        ('bare argv)
        ('told (list 'told '(out) argv))
        ('input (list 'input (sinopia-secret "secret" "text") argv))))
    (sinopia-gen-tuple (list (sinopia-gen-list (sinopia-gen-string))
                             (sinopia-gen-element '(bare told input))))))
  "A command: see `sinopia-effect--command-p'.")

(defconst sinopia-effect--code
  (sinopia-card-of 'sinopia-effect-code
                   (lambda (value) (and (integerp value) (<= 0 value 255)))
                   (sinopia-gen-element '(0 1 2 3 130 255)))
  "The code a plan leaves with: one that a process can leave with, from 0 to 255.
One more would be 0 to who waits for it.")

(sinopia-defdata sinopia-effect
  (out (text sinopia-effect--text))     ; on the standard output
  (say (text sinopia-effect--text))     ; on the standard error
  (write (path sinopia-effect--path) (text sinopia-effect--text))
  ;; K takes (ok TEXT) or (err REASON) and gives a plan.
  (read (path sinopia-effect--path) (k sinopia-effect--then))
  ;; A command that only reads; K as for `run'.  ARGV, in all three, may be (input SECRET ARGV)
  ;; or (told STREAMS ARGV): see `sinopia-effect-told'.
  (ask (argv sinopia-effect--command) (k sinopia-effect--then))
  ;; K takes (ok OUTPUT) or (err REASON) and gives a plan.
  (run (argv sinopia-effect--command) (k sinopia-effect--then))
  ;; As `run', and who watches sees what it prints, on stderr.
  (live (argv sinopia-effect--command) (k sinopia-effect--then))
  ;; A person is asked: TEXT on the terminal, K takes (ok LINE) or (err no-person).
  (prompt (text sinopia-effect--text) (k sinopia-effect--then))
  (exit (code sinopia-effect--code)))

(defconst sinopia-effect-stdin "/dev/stdin"
  "The path that reads as what the script is given on its standard input.
A script that wants it asks for it, with `sinopia-effect-read': one that does
not ask leaves it where it is.  In `sinopia-effect-denote' it is a file like
the others, with this path.")

;;;; What each effect does

(defconst sinopia-effect-kinds
  '((out says) (say says)
    (write changes)
    (read reads k) (ask reads k)
    (run changes k) (live changes k)
    (prompt reads k)
    (exit leaves))
  "What each effect does, by its constructor: rows (TAG KIND) or (TAG KIND k).
KIND is `says' for what only prints, `reads' for what asks the world and
changes nothing, `changes' for what may change it, `leaves' for what ends the
plan.  With k the effect is (TAG WHAT K), and goes on with the plan that K
makes of its answer.
This is the one place that says it.  What cuts a plan at its changes asks
here, and so does who writes another way of cutting one: a constructor that is
added is added here, and none is let through because a list forgot it.")

(defun sinopia-effect--row (effect)
  "The row of EFFECT in `sinopia-effect-kinds'.
What is not an effect is refused: (wrong-type-argument sinopia-effect EFFECT)."
  (if (funcall (sinopia-card-pred sinopia-effect) effect)
      (assq (car effect) sinopia-effect-kinds)
    (signal 'wrong-type-argument (list 'sinopia-effect effect))))

(defun sinopia-effect-kind (effect)
  "What EFFECT does: `says', `reads', `changes' or `leaves'.
See `sinopia-effect-kinds'.  What is not an effect is refused."
  (nth 1 (sinopia-effect--row effect)))

(defun sinopia-effect--through (effect function)
  "EFFECT, with the plan it goes on with, if it does, passed through FUNCTION."
  (pcase (sinopia-effect--row effect)
    (`(,tag ,_ k)
     (pcase-let ((`(,_ ,what ,k) effect))
       (list tag what (lambda (answer) (funcall function (funcall k answer))))))
    (_ effect)))

;;;; Secrets, and commands fed with one

;; A secret is a text that is never printed: (secret NAME), whose NAME is a symbol that no one
;; else has and whose value is the text.  Printed, by `format', `prin1' or anything else, it is
;; (secret NAME): Lisp does not print the value of a symbol.  So a plan, a trace, an error
;; that carries one shows its name, and not because a filter caught it.  Read back, it is a
;; symbol like any other, with no text: what is read from a printed secret is not a secret.
;;
;; A secret goes to a command on its standard input, never among its arguments, where the
;; list of processes, a trace and a dry run would show it: (input SECRET ARGV) is the command
;; ARGV fed with SECRET.  It lives in memory and in the pipe, and not on disk.

(defun sinopia-secret (name text)
  "A secret: TEXT, printed as (secret NAME) wherever it is printed."
  (let ((symbol (make-symbol name)))
    (set symbol text)
    (list 'secret symbol)))

(defun sinopia-secret-p (value)
  "Whether VALUE is a secret that holds its text: see `sinopia-secret'."
  (pcase value
    (`(secret ,(and symbol (pred symbolp)))
     (and (not (eq symbol (intern-soft (symbol-name symbol)))) (boundp symbol)))))

(defun sinopia-secret-text (secret)
  "The text of SECRET."
  (unless (sinopia-secret-p secret) (signal 'wrong-type-argument (list 'sinopia-secret-p secret)))
  (symbol-value (cadr secret)))

(defun sinopia-effect-input (secret argv)
  "The command ARGV with SECRET on its standard input: a command, as ARGV is."
  (unless (sinopia-secret-p secret) (signal 'wrong-type-argument (list 'sinopia-secret-p secret)))
  (list 'input secret argv))

;; What a command tells, as it comes, is one rule for all: (told STREAMS COMMAND) is COMMAND,
;; of which STREAMS, some of (out err), are the story while it runs.  A command that does not
;; say tells its error, and a `live' one its output too.  And a command that fails tells its
;; error however it said: why it failed is never lost.

(defun sinopia-effect-told (streams command)
  "COMMAND, of which STREAMS, some of out and err, are told as they come."
  (unless (and (listp streams) (seq-every-p (lambda (stream) (memq stream '(out err))) streams))
    (signal 'wrong-type-argument (list 'sinopia-effect-streams streams)))
  (list 'told streams command))

(defun sinopia-effect--bare (command)
  "COMMAND without what it tells: a list of arguments or (input SECRET ARGV)."
  (pcase command (`(told ,_ ,inner) (sinopia-effect--bare inner)) (_ command)))

(defun sinopia-effect--told (command default)
  "The streams COMMAND tells as they come: what it says, or DEFAULT."
  (pcase command (`(told ,streams ,_) streams) (_ default)))

(defun sinopia-effect--argv (command)
  "The arguments of COMMAND: a list of them, (input SECRET ARGV), (told STREAMS C)."
  (pcase (sinopia-effect--bare command) (`(input ,_ ,argv) argv) (bare bare)))

(defun sinopia-effect--show (command)
  "COMMAND as a line: its arguments, and what it is fed with, by its name."
  (pcase (sinopia-effect--bare command)
    (`(input ,secret ,argv) (format "%s < %S" (sinopia-codec-show sinopia-argv argv) secret))
    (bare (sinopia-codec-show sinopia-argv bare))))

;;;; The one eliminator, on a world given by four functions

(defun sinopia-effect--printed (result)
  "What a command that gave RESULT printed: the pair (OUTPUT . ERROR).
One that could not be started printed nothing."
  (pcase result
    (`(ok ,output) (cons output ""))
    (`(err (exit ,_ ,output ,error)) (cons output error))
    (_ '("" . ""))))

(defun sinopia-effect--story (result told emit)
  "The story of a command that gave RESULT and told TOLD as it came, for ERR.
Its error is always in it; its output if it told it.  A command that failed and
did not tell its error tells it now, to EMIT: why it failed is never lost."
  (pcase-let ((`(,output . ,error) (sinopia-effect--printed result)))
    (when (and (eq (car result) 'err) (not (memq 'err told)) (not (string-empty-p error)))
      (funcall emit 'tell error))
    (concat (if (memq 'out told) output "") error)))

(defun sinopia-effect--step (plan state read write emit)
  "Do the first effect of PLAN from STATE, as far as it is done without waiting.
READ, WRITE and EMIT are as in `sinopia-effect--loop'.  What comes back says
how the plan goes on, and is one of:
  (end CODE STATE): the plan is over;
  (on PLAN OUT ERR STATE): it goes on with PLAN from STATE, and OUT and ERR,
    texts, were printed: they were given to EMIT;
  (command STATE COMMAND TOLD GO): COMMAND is to be run, and tells TOLD as it
    comes; GO makes of its result the (on ...) to go on with;
  (person STATE GO): a person is to be asked, and the question was said; GO
    makes of (RESULT . STATE), the answer and the state after, the (on ...).
The plan that a reading goes on with comes before the rest; `exit' leaves the
rest undone.  What is not an effect is refused, before anything of it is done:
also one with a field that is not of its type."
  (when plan (sinopia-effect--row (car-safe plan)))
  (pcase-exhaustive plan
    ('nil (list 'end 0 state))
    (`((exit ,code) . ,_) (list 'end code state))
    (`((out ,text) . ,rest)
     (funcall emit 'out text)
     (list 'on rest text "" state))
    (`((say ,text) . ,rest)
     (funcall emit 'say text)
     (list 'on rest "" text state))
    (`((write ,path ,text) . ,rest) (list 'on rest "" "" (funcall write state path text)))
    (`((read ,path ,k) . ,rest)
     (list 'on (append (funcall k (funcall read state path)) rest) "" "" state))
    (`((,(and kind (or 'ask 'run 'live)) ,command ,k) . ,rest)
     ;; A `live' command is watched whole: what it prints is the story too.
     (let ((told (sinopia-effect--told command (if (eq kind 'live) '(out err) '(err)))))
       (list 'command state command told
             (lambda (result)
               (list 'on (append (funcall k result) rest)
                     "" (sinopia-effect--story result told emit) state)))))
    ;; The question is said, as `say' says it; then the person answers.
    (`((prompt ,text ,k) . ,rest)
     (funcall emit 'say text)
     (list 'person state
           (pcase-lambda (`(,answer . ,state))
             (list 'on (append (funcall k answer) rest) "" text state))))))

(defun sinopia-effect--answered (step run prompt emit later)
  "STEP; or, if STEP asks the world and it answers at once, how the plan goes on.
If the answer is to come it is (waiting): it will go to LATER of the GO of STEP.
RUN and PROMPT are as in `sinopia-effect--loop'."
  (pcase step
    (`(command ,state ,command ,told ,go)
     (pcase (funcall run state command emit told (funcall later go))
       (`(now ,result) (funcall go result))
       (_ '(waiting))))
    (`(person ,state ,go)
     (pcase (funcall prompt state (funcall later go))
       (`(now ,answered) (funcall go answered))
       (_ '(waiting))))
    (_ step)))

(defun sinopia-effect--loop (plan state read write run prompt emit alive then)
  "Go through PLAN from STATE, and give THEN the list (OUT ERR CODE STATE).
This is the one eliminator of a plan: what waits for a command and what does
not are this loop, in two worlds.  What each effect does is in
`sinopia-effect--step'.
The world is four functions.  READ takes the state and a path and gives a
result; WRITE takes the state, a path and a text and gives the new state.  RUN
takes the state, a command, EMIT, the streams the command tells as they come
and, last, the function its result goes to; what it tells is its to emit.
PROMPT takes the state and the function that (RESULT . STATE) goes to: what a
person answered to the question just said, and the state after.  RUN and
PROMPT answer in one of two ways: at once, and then they give (now ANSWER) and
do not call the function; or later, and then they give anything else and call
the function when the answer comes.
EMIT is called with `out', `say' or `tell' and the text, as each is printed:
`say' for what the plan says, `tell' for what a command tells.  Both are in
ERR, as on a terminal: see `sinopia-effect-told'.
Before each effect ALIVE is asked: if it says nil the plan is stopped, and its
code is 130.  If the plan ends without having waited for an answer, what THEN
gives is what this gives."
  ;; `cond' around `next', so that it is a tail call, or a long plan would go as deep as it is
  ;; long: `pcase' may put what its clauses share in a function.
  (named-let next ((plan plan) (out "") (err "") (state state))
    (if (not (funcall alive))
        (funcall then (list out err 130 state))
      (let* (;; Where the plan goes on when an answer comes by its function.
             (later (lambda (go)
                      (lambda (answer)
                        (pcase-let ((`(on ,plan ,more-out ,more-err ,state) (funcall go answer)))
                          (next plan (concat out more-out) (concat err more-err) state)))))
             (step (sinopia-effect--answered (sinopia-effect--step plan state read write emit)
                                             run prompt emit later)))
        (cond ((eq (car step) 'end) (funcall then (list out err (nth 1 step) (nth 2 step))))
              ((eq (car step) 'on)
               (next (nth 1 step)
                     (concat out (nth 2 step)) (concat err (nth 3 step)) (nth 4 step)))
              ;; It waits: the plan goes on from `later'.
              (t nil))))))

(defun sinopia-effect-fold (plan state read write run prompt &optional emit)
  "Go through PLAN from STATE, in a world given by functions that answer at once.
The answer is the list (OUT ERR CODE STATE).  `sinopia-effect-denote' is this in
a world of alists; this is for a world that computes what it answers.
READ takes the state and a path and gives a result; WRITE takes the state, a
path and a text and gives the new state; RUN takes the state, a command, EMIT
and the streams the command tells as they come, and gives a result; PROMPT
takes the state and gives (RESULT . STATE), what a person answered and the
state after.  EMIT, if given, is called with `out', `say' or `tell' and the
text, as each is printed.  It is `sinopia-effect--loop', which says the rest."
  (sinopia-effect--loop
   plan state read write
   (lambda (state command emit told _then) (list 'now (funcall run state command emit told)))
   (lambda (state _then) (list 'now (funcall prompt state)))
   (or emit #'ignore) #'always #'identity))

;; The name it had when only Sinopia called it, and others did all the same.
(define-obsolete-function-alias 'sinopia-effect--fold #'sinopia-effect-fold "0.1.0")

(defun sinopia-effect-denote (plan &optional world)
  "What PLAN means in WORLD: the list (OUT ERR CODE FILES).  Nothing is touched.
WORLD is a plist: :files is an alist from paths to texts, and :commands an alist
from lists of arguments to the results they give; a command fed with a secret is
(input TEXT ARGV), with the text of the secret.  FILES is the alist of the
files afterwards, sorted by path.  A file is known by the normal form of its
path, `sinopia-path-normal', in :files and in FILES and when the plan names
it: a, ./a and b/../a are one file, as they are on a disk.
A file that is not there reads as (err (file-missing PATH)), a command with no
answer as (err (no-answer ARGV)).
A command means its answer, and that what the answer says it printed on its
standard error, and of a live one on its output too, is in ERR: the story.
A world says the story of a command that failed: (ok OUTPUT) has none.
:person is the list of the lines a person answers, in order; past them, a
question reads as (err no-person), as where no one is there to answer."
  (pcase-let ((`(,out ,err ,code (,files . ,_))
               (apply #'sinopia-effect-fold plan (sinopia-effect--meaning world))))
    (list out err code files)))

(defun sinopia-effect--meaning (world)
  "WORLD, as `sinopia-effect-denote' takes it, as a state and four functions.
The list (STATE READ WRITE RUN PROMPT), as `sinopia-effect-fold' takes them."
  ;; The state is (FILES . ANSWERS): the files, and what the person has still to answer.
  ;; A file is known by the normal form of its path: a, ./a and b/../a are one, as on a disk.
  (let ((commands (plist-get world :commands)))
    (list
     (cons (seq-sort-by #'car #'string<
                        (seq-map (pcase-lambda (`(,path . ,text)) (cons (sinopia-path-normal path) text))
                                 (plist-get world :files)))
           (plist-get world :person))
     (pcase-lambda (`(,files . ,_) path)
       (let ((file (assoc (sinopia-path-normal path) files)))
         (if file (sinopia-ok (cdr file)) (sinopia-err (list 'file-missing path)))))
     (pcase-lambda (`(,files . ,answers) path text)
       (let ((name (sinopia-path-normal path)))
         (cons (seq-sort-by #'car #'string<
                            (cons (cons name text)
                                  (seq-remove (lambda (file) (equal (car file) name)) files)))
               answers)))
     (lambda (_state command _emit _told)
       ;; A command fed with a secret means what it does with the text: the world says it so.
       (let* ((key (pcase (sinopia-effect--bare command)
                     (`(input ,secret ,argv) (list 'input (sinopia-secret-text secret) argv))
                     (bare bare)))
              (answer (assoc key commands)))
         (if answer (cdr answer) (sinopia-err (list 'no-answer (sinopia-effect--argv command))))))
     (lambda (state)
       (pcase state
         (`(,files ,answer . ,answers) (cons (sinopia-ok answer) (cons files answers)))
         (_ (cons (sinopia-err 'no-person) state)))))))

;;;; Plans that change nothing

(defun sinopia-effect-instead (plan instead &optional which)
  "PLAN up to its first effect that WHICH takes, and then what INSTEAD gives.
WHICH takes an effect and says whether it is one of those; without it they are
the effects that change the world, of kind `changes'.  INSTEAD takes that effect
and gives the plan that takes its place.  The plans that the effects before it
go on with are cut in the same way, each at its own first: for nothing to
follow at all, the plan of INSTEAD ends with `exit'.
What is not an effect is refused, and not let through."
  ;; `cond', not `pcase', so that `next' is a tail call: see `sinopia-effect--loop'.
  (let ((which (or which (lambda (effect) (eq (sinopia-effect-kind effect) 'changes))))
        (cut (lambda (which) (lambda (plan) (sinopia-effect-instead plan instead which)))))
    (named-let next ((rest plan) (done nil))
      (cond ((null rest) (reverse done))
            ((funcall which (car rest)) (append (reverse done) (funcall instead (car rest))))
            (t (next (cdr rest)
                     (cons (sinopia-effect--through (car rest) (funcall cut which)) done)))))))

(defun sinopia-effect--words (effect)
  "EFFECT, a `write', a `run' or a `live', in a few words."
  (pcase-exhaustive effect
    (`(write ,path ,_) (format "write %s" path))
    (`(,(or 'run 'live) ,command ,_) (format "run %s" (sinopia-effect--show command)))))

(defun sinopia-effect-dry (plan)
  "PLAN, but its first change is said instead of made, and it ends there.
It is said on the standard error: it is the story, not an output of the plan.
What it reads and asks, it does: that is how it knows what it would change."
  (sinopia-effect-instead
   plan (lambda (effect)
          (list (sinopia-effect-say (format "would %s\n" (sinopia-effect--words effect)))
                (sinopia-effect-exit 0)))))

(defun sinopia-effect-reading (plan)
  "PLAN, held to reading: at its first change it says so and leaves with 1."
  (sinopia-effect-instead
   plan (lambda (effect)
          (list (sinopia-effect-say (format "refused, this only reads: %s\n"
                                            (sinopia-effect--words effect)))
                (sinopia-effect-exit 1)))))

;;;; A plan read as its prediction

(defconst sinopia-effect--predicted (make-symbol "sinopia-effect--predicted")
  "What a change answers in `sinopia-effect-predict', in place of what it printed.
It is a value and not a text, so that a plan cannot take it for one: what takes
a text apart refuses it, as `car' refuses a number.  It is a symbol that no one
else has, as the name of a secret is: `length', `upcase', `concat' and
`string-match' refuse a symbol, and shown, by `format', it is its name.")

(defconst sinopia-effect--unpredictable
  (list (sinopia-effect-say "not predictable: it uses what a change printed\n")
        (sinopia-effect-exit 1))
  "The plan a prediction ends with, when the plan uses what a change printed.")

(defun sinopia-effect--predicted-p (value)
  "Whether VALUE is what a change printed, or holds it, or is a text that shows it."
  (cond ((eq value sinopia-effect--predicted) t)
        ((stringp value) (and (string-search (symbol-name sinopia-effect--predicted) value) t))
        ((consp value) (or (sinopia-effect--predicted-p (car value))
                           (sinopia-effect--predicted-p (cdr value))))))

(defun sinopia-effect--shown (effect)
  "What a prediction shows of EFFECT: all it carries, but the text of a `write'.
And but the function it goes on with."
  (pcase effect
    (`(write ,path ,_) path)
    (_ (seq-remove #'functionp (cdr-safe effect)))))

(defun sinopia-effect--as-written (effect)
  "EFFECT; but a `write' of what a change printed, as a `write' of a text.
A prediction does not write, so what the text would be does not matter to it:
the effect is asked whether it is one as if the text were there."
  (pcase effect
    (`(write ,path ,(pred (eq sinopia-effect--predicted))) (sinopia-effect-write path ""))
    (_ effect)))

(defun sinopia-effect--foreseen (k answer)
  "The plan that K makes of ANSWER, in a prediction.
If K takes what a change printed apart as a text, it is refused: then the plan
is the one that says so, `sinopia-effect--unpredictable'."
  (condition-case condition
      (funcall k answer)
    (wrong-type-argument
     (if (memq sinopia-effect--predicted condition)
         sinopia-effect--unpredictable
       (signal (car condition) (cdr condition))))))

(defun sinopia-effect-predict (plan &optional written)
  "PLAN read as its prediction: its changes are taken as made, and not made.
What it reads and asks, it does.  Each change is said, as `sinopia-effect-dry'
says it, on the standard error, and not made: after a `write' the plan goes
on, after a `run' or a `live' it goes on as if the command had succeeded.  So
what the plan prints on its standard output is what it would print, if what
follows a change asks only whether it succeeded.
What the change printed no one knows: the plan is given, in its place, a value
that is not a text.  A plan that uses it is not predictable: that is said, and
it leaves with 1.  It uses it if it prints it, names a file or a command with
it, or takes it apart as a text; keeping it in a file is not using it, until
the file is read and used.  A plan that only asks what it is, or compares it,
with `stringp', `equal' or `string=', is answered no: that is not seen, and
what it prints then may not be what it would print.
A file that the plan wrote reads as it wrote it, by whatever spelling of its
path: WRITTEN, an alist from normal paths to texts, has those written so far.
A command sees the files as they are."
  ;; `cond', not `pcase', so that `next' is a tail call: see `sinopia-effect--loop'.
  (named-let next ((rest plan) (done nil) (written written))
    (pcase-let* ((effect (car rest))
                 ;; Before it is asked whether it is an effect: what a change printed is no text.
                 (shown (and rest (sinopia-effect--predicted-p (sinopia-effect--shown effect))))
                 (`(,tag ,kind ,goes-on)
                  (and rest (not shown) (sinopia-effect--row (sinopia-effect--as-written effect))))
                 (known (and (eq tag 'read) (assoc (sinopia-path-normal (nth 1 effect)) written))))
      (cond ((null rest) (reverse done))
            (shown (append (reverse done) sinopia-effect--unpredictable))
            ((eq kind 'changes)
             (next (append (and goes-on
                                (sinopia-effect--foreseen
                                 (nth 2 effect) (sinopia-ok sinopia-effect--predicted)))
                           (cdr rest))
                   (cons (sinopia-effect-say (format "would %s\n" (sinopia-effect--words effect)))
                         done)
                   (if (eq tag 'write)
                       (cons (cons (sinopia-path-normal (nth 1 effect)) (nth 2 effect)) written)
                     written)))
            (known (next (append (sinopia-effect--foreseen (nth 2 effect) (sinopia-ok (cdr known)))
                                 (cdr rest))
                         done written))
            ((eq kind 'reads)
             ;; What comes after goes inside: it reads what the answer makes the plan write.
             (pcase-let ((`(,_ ,what ,k) effect) (after (cdr rest)))
               (reverse (cons (list tag what
                                    (lambda (answer)
                                      (sinopia-effect-predict
                                       (append (sinopia-effect--foreseen k answer) after)
                                       written)))
                              done))))
            (t (next (cdr rest) (cons effect done) written))))))

;;;; Commands in a row

(defun sinopia-effect-run-each (commands failed then)
  "The plan that runs COMMANDS in order, and then goes on with the plan THEN.
At the first that does not give ok no other is run, and THEN is left out: the
plan goes on with what FAILED gives, of that command and of the reason.  What
the commands print is not kept."
  (pcase commands
    ('nil then)
    (`(,argv . ,rest)
     (list (sinopia-effect-run
            argv (lambda (result)
                   (pcase-exhaustive result
                     (`(ok ,_) (sinopia-effect-run-each rest failed then))
                     (`(err ,reason) (funcall failed argv reason)))))))))

;;;; The effect

(defun sinopia-effect--read-file (_state path)
  "The text of the file PATH as a result; see `sinopia-effect-denote'.
The standard input reads to its end: it is not a regular file, and it is read
all the same.  A file that is there and cannot be read is missing, to a plan:
so is one named with a slash at its end, as a directory is."
  (if (or (file-regular-p path) (equal path sinopia-effect-stdin))
      (condition-case nil
          (sinopia-ok (with-temp-buffer (insert-file-contents path) (buffer-string)))
        (file-error (sinopia-err (list 'file-missing path))))
    (sinopia-err (list 'file-missing path))))

(defun sinopia-effect--run-process (_state command emit told)
  "Run COMMAND, a list of strings, with no shell; no input but its secret, if any.
The result is (ok OUTPUT) if it exits with zero, (err (exit CODE OUTPUT ERROR))
if it does not, and (err CONDITION) if it could not be started.  What it printed
is kept either way: a code that is not zero is not always a failure, and then
the answer is in OUTPUT.  What it says on its standard error is the story, and
is given to EMIT as it comes, as `tell', if TOLD has err; what it prints on its
output, if TOLD has out.  The output of a command is never that of the plan."
  (let ((errors (generate-new-buffer " sinopia-effect-errors" t)))
    (unwind-protect
        (with-temp-buffer
          (pcase (sinopia-effect--start command emit told (current-buffer) errors)
            (`(ok (,process ,pipe))
             (while (process-live-p process) (accept-process-output process 1))
             (sinopia-effect--ended process pipe errors))
            (failed failed)))
      (when (get-buffer-process errors) (delete-process (get-buffer-process errors)))
      (kill-buffer errors))))

(defun sinopia-effect--start (command emit told output errors)
  "Start COMMAND, as `sinopia-effect--run-process' says, and do not wait for it.
What it prints goes to the buffer OUTPUT, what it says to the buffer ERRORS, and
to EMIT as there.  The result is (ok (PROCESS PIPE)), PIPE the one of its
error, or (err CONDITION) if it could not be started."
  (let ((argv (sinopia-effect--argv command))
        (keep (lambda (shown)
                (lambda (process text)
                  (with-current-buffer (process-buffer process) (insert text))
                  (when shown (funcall emit 'tell text))))))
    (pcase (sinopia-try
            (lambda ()
              (let ((pipe (make-pipe-process
                           :name "sinopia-effect-errors" :buffer errors :noquery t
                           :coding 'utf-8-unix :filter (funcall keep (memq 'err told))
                           :sentinel #'ignore)))
                (list (make-process
                       :name (car argv) :command argv :buffer output
                       :connection-type 'pipe :noquery t :coding 'utf-8-unix
                       :stderr pipe :filter (funcall keep (memq 'out told)) :sentinel #'ignore)
                      pipe))))
      ((and `(ok (,process ,_)) started)
       ;; A command may end before its input is sent or closed, and then Emacs signals:
       ;; that is no failure, its code says how it went.
       (ignore-errors
         ;; A secret goes by the pipe, never by a file.
         (pcase (sinopia-effect--bare command)
           (`(input ,secret ,_) (process-send-string process (sinopia-secret-text secret))))
         (process-send-eof process))
       started)
      (failed failed))))

(defun sinopia-effect--ended (process pipe errors)
  "The result of PROCESS, which is over, as `sinopia-effect--run-process' gives it.
What it and PIPE have still to say is read first; ERRORS is the buffer of PIPE."
  (while (accept-process-output process 0))
  (while (accept-process-output pipe))
  (let ((output (with-current-buffer (process-buffer process) (buffer-string))))
    (if (equal (process-exit-status process) 0)
        (sinopia-ok output)
      (sinopia-err (list 'exit (process-exit-status process) output
                         (with-current-buffer errors (buffer-string)))))))

(defun sinopia-effect--run-later (work command emit told then)
  "Start COMMAND for the plan WORK stands for, and give THEN its result when over.
The result is the one of `sinopia-effect--run-process'.  The process is marked
with WORK, so that killing WORK kills it.  This gives nil.
A command that cannot be started has its result at once: then this gives
\(now RESULT), and THEN is not called.  See `sinopia-effect--loop'."
  (let ((output (generate-new-buffer " sinopia-effect-output" t))
        (errors (generate-new-buffer " sinopia-effect-errors" t))
        (clean (lambda (output errors)
                 (when (get-buffer-process errors) (delete-process (get-buffer-process errors)))
                 (kill-buffer output)
                 (kill-buffer errors))))
    (pcase (sinopia-effect--start command emit told output errors)
      (`(ok (,process ,pipe))
       (process-put process 'sinopia-effect-work work)
       (set-process-sentinel process
                             (lambda (process _change)
                               (unless (process-live-p process)
                                 (let ((result (sinopia-effect--ended process pipe errors)))
                                   (funcall clean output errors)
                                   (funcall then result)))))
       nil)
      (failed
       (funcall clean output errors)
       (list 'now failed)))))

(defun sinopia-effect--terminal-line ()
  "The next line of /dev/tty, with its newline; an error if there is no terminal.
Emacs reads it itself, a byte at a time, for the line has no length to ask for:
a command could not, it is started in a session of its own, without terminal."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (while (not (eq (char-before) ?\n))
      (when (equal (cadr (insert-file-contents-literally "/dev/tty" nil nil 1)) 0)
        (signal 'end-of-file nil))
      (goto-char (point-max)))
    (decode-coding-string (buffer-string) 'utf-8-unix)))

(defun sinopia-effect--ask-person (state)
  "The line that the person at the terminal answers, as a result, and STATE.
See `sinopia-effect-denote'.
It is read from /dev/tty, not from the standard input, which may be what the
script was given.  With no terminal, or nothing answered, it is (err no-person)."
  (cons (condition-case nil
            (sinopia-ok (string-trim-right (sinopia-effect--terminal-line) "\n"))
          (error (sinopia-err 'no-person)))
        state))

(defun sinopia-effect-perform (plan &optional emit)
  "Do PLAN to the world, from `default-directory': the list (OUT ERR CODE nil).
This is where files are read and written and commands are run: here, and in
`sinopia-effect-perform-later', which does the same without waiting.
What the plan prints is in OUT and ERR; it is also given to EMIT as it comes,
with `out', `say' or `tell' before it, so that what was printed before an
error is not lost."
  ;; ponytail: texts are UTF-8; bytes when a script needs them.
  (let ((coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (sinopia-effect-fold plan nil
                         #'sinopia-effect--read-file
                         (lambda (_state path text) (write-region text nil path nil 'silent) nil)
                         #'sinopia-effect--run-process
                         #'sinopia-effect--ask-person
                         emit)))

(defvar-local sinopia-effect--stopped nil
  "Non-nil in the buffer of a plan done later once it is being killed.")

(defun sinopia-effect-perform-later (plan then &optional emit prompt)
  "Do PLAN as `sinopia-effect-perform' does, without waiting; give its buffer.
When the plan is over THEN is called with (OUT ERR CODE nil).  A command goes
on when it ends, and Emacs is free meanwhile: this is the eliminator for a plan
inside Emacs, where a person works while it runs.  EMIT is as there.  PROMPT,
if given, takes the function the answer of the person goes to, (ok LINE) or
\(err REASON); without it nobody answers, (err no-person).  The plan is done
from `default-directory' as it is now.  Killing the buffer stops the plan: the
command that runs is killed, nothing more is done, and the code is 130."
  ;; Its hooks run: killing it is how the plan is stopped.
  (let ((work (generate-new-buffer " sinopia-effect-work")))
    (with-current-buffer work
      (add-hook 'kill-buffer-hook
                (lambda ()
                  ;; The command killed ends while the buffer still lives: it says no more.
                  (setq-local sinopia-effect--stopped t)
                  (seq-do #'delete-process
                          (seq-filter (lambda (process)
                                        (eq (process-get process 'sinopia-effect-work) work))
                                      (process-list))))
                nil t))
    ;; In WORK, whose directory is the one of now: a command ends later, in another buffer.
    (with-current-buffer work
      (sinopia-effect--loop
       plan nil
       (lambda (_state path)
         (with-current-buffer work
           (let ((coding-system-for-read 'utf-8-unix)) (sinopia-effect--read-file nil path))))
       (lambda (_state path text)
         (with-current-buffer work
           (let ((coding-system-for-write 'utf-8-unix)) (write-region text nil path nil 'silent)))
         nil)
       ;; A command answers later, by the function, unless it cannot be started.
       (lambda (_state command emit told then)
         (with-current-buffer work (sinopia-effect--run-later work command emit told then)))
       ;; Where nobody is asked the answer is here at once.  What PROMPT gives is not an answer.
       (lambda (state then)
         (if prompt
             (progn (funcall prompt (lambda (answer) (funcall then (cons answer state)))) nil)
           (list 'now (cons (sinopia-err 'no-person) state))))
       (or emit #'ignore)
       (lambda () (and (buffer-live-p work)
                       (not (buffer-local-value 'sinopia-effect--stopped work))))
       (lambda (result)
         (when (buffer-live-p work) (kill-buffer work))
         (funcall then result))))
    work))

;;;; A script

(cl-defstruct (sinopia-script-input (:constructor sinopia-script-input (&key argv cwd env))
                                    (:copier nil))
  "What a script may know before it reads anything, as a value.
ARGV is the list of its arguments, CWD the directory it was started in, and ENV
the environment of the process: an alist from the names to the values."
  (argv nil :read-only t)
  (cwd nil :read-only t)
  (env nil :read-only t))

(defvar sinopia-script-argv nil
  "The arguments of the script that `sinopia-script-run' is running.")

(defun sinopia-script--print (channel text)
  "Print TEXT on the standard output if CHANNEL is `out', else on the error."
  (let ((coding-system-for-write 'utf-8-unix))
    (if (memq channel '(say tell))
        (princ text #'external-debugging-output)
      ;; Not `princ': into a pipe it would wait for the buffer to fill, and what a long
      ;; command prints would be seen when it ends.
      (send-string-to-terminal (encode-coding-string text 'utf-8-unix)))))

(defun sinopia-script--emit (story)
  "What prints what a plan prints, as it comes; what commands tell goes to STORY.
STORY is a file, to which it is added, or nil for the standard error, as a shell
does with 2>>STORY: where the story goes is the business of who starts the
script, not of its plan, and it is not a change the plan makes to the world."
  (if (not story) #'sinopia-script--print
    (lambda (channel text)
      (if (eq channel 'tell)
          (let ((coding-system-for-write 'utf-8-unix))
            ;; What commands tell may be what only who started the script may see.
            (with-file-modes #o600 (write-region text nil story t 'silent)))
        (sinopia-script--print channel text)))))

(defun sinopia-script--leave (code err)
  "Print ERR on the standard error and leave Emacs with CODE."
  (sinopia-script--print 'say err)
  (kill-emacs code))

(defvar sinopia-script--loading nil
  "Whether `sinopia-script-load' is loading a script, only to have its functions.")

(defun sinopia-script-main (plan &optional story)
  "Run a script: PLAN takes the input and gives the plan to do.
STORY, if given, takes the input too, and gives the file to which what
commands tell goes, or nil for the standard error: see `sinopia-script--emit'.
If anything was told there, its path is said last.  Emacs leaves with the code
of the plan.  Under `sinopia-script-load' nothing is done."
  (unless sinopia-script--loading
    (let* ((input (sinopia-script-input
                   :argv sinopia-script-argv
                   :cwd default-directory
                   :env (seq-map (lambda (variable)
                                   (let ((equals (string-search "=" variable)))
                                     (cons (substring variable 0 equals)
                                           (and equals (substring variable (1+ equals))))))
                                 process-environment)))
           (file (and story (funcall story input))))
      (when file (make-directory (file-name-directory (expand-file-name file)) t))
      (let ((code (nth 2 (sinopia-effect-perform (funcall plan input) (sinopia-script--emit file)))))
        (when (and file (file-exists-p file))
          (sinopia-script--print 'say (format "story: %s\n" (abbreviate-file-name file))))
        (kill-emacs code)))))

(defun sinopia-script-load (file)
  "Load the script FILE without running it: its last line does nothing.
For the tests of a script, which take its plan with `sinopia-effect-denote'."
  (let ((sinopia-script--loading t))
    (load (expand-file-name file) nil t t)))

(defun sinopia-script--lexical-p (file)
  "Whether FILE says lexical-binding: t in its first two lines."
  (with-temp-buffer
    (insert-file-contents file)
    (and (re-search-forward "lexical-binding: *t" (line-end-position 2) t) t)))

(defun sinopia-script-run ()
  "Load the script named on the command line, with what follows as its arguments.
For bin/giornata, after -f, with -- SCRIPT ARGUMENT... as the rest of the line.
A script that is not there or is not lexical leaves with 2, an error with 1 and
one line; with GIORNATA_DEBUG in the environment the error shows its backtrace."
  (pcase-let ((`(,script . ,argv) (if (equal (car command-line-args-left) "--")
                                      (cdr command-line-args-left)
                                    command-line-args-left))
              (debug (getenv "GIORNATA_DEBUG")))
    ;; Emacs would take what is left for files to visit and options of its own.
    (setq command-line-args-left nil
          sinopia-script-argv argv
          backtrace-on-error-noninteractive (and debug t))
    (cond ((not (and script (file-regular-p script)))
           (sinopia-script--leave 2 (format "giornata: no script %s\n" (or script ""))))
          ((not (sinopia-script--lexical-p script))
           (sinopia-script--leave
            2 (format "giornata: %s: no lexical-binding: t in the first two lines\n" script)))
          ;; A full name: `load' would look for a relative one along the load-path.
          (debug (load (expand-file-name script) nil t t))
          (t (condition-case condition
                 (load (expand-file-name script) nil t t)
               (error (sinopia-script--leave
                       1 (concat (error-message-string condition) "\n"))))))))

(provide 'sinopia-effect)
;;; sinopia-effect.el ends here
