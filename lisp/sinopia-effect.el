;;; sinopia-effect.el --- A script is a plan, and one place does it  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A plan is a value, a list of effects: `sinopia-plan' says what it is and what it means, and
;; touches nothing.  This file is the other part, the one place that does a plan: here files
;; are read and written, commands are run, a person is asked, and a script prints and leaves.
;; Who requires this has both.
;;
;; `sinopia-effect-perform' is the function that touches the world.  It is the fold of
;; `sinopia-plan' in a world that is there, and its law is that it does to the disk what the
;; meaning, `sinopia-effect-denote', does to the alist.  So the effect is tested once, for
;; every script there will be.
;;
;; Inside Emacs a plan must not stop Emacs while a command runs: `sinopia-effect-perform-later'
;; does it without waiting, and gives its answer to a function when it is over.  So the world
;; is touched in two functions, not in one; the law of the second is that of the first: it does
;; to the disk what the meaning does to the alist.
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
(require 'sinopia-sum)
(require 'sinopia-plan)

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
