;;; sinopia-effect.el --- A script is a plan, and one place does it  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A script reads, computes, and changes the world: files, processes, what it prints.  Here it
;; is a function from its input (the arguments, the directory) to a plan, and a plan is a value:
;; a list of effects, the constructors of the sum `sinopia-effect'.  Nothing has happened yet.
;; `sinopia-effect-perform' is the only function that touches the world.
;;
;; What a plan means is said without the world: `sinopia-effect-denote', on files that are an
;; alist and on commands whose answers are given.  The law of `sinopia-effect-perform' is that
;; it does to the disk what the meaning does to the alist.  So a script is tested on values,
;; and the effect is tested once, for every script there will be.
;;
;; An effect that reads (`read', `run') carries a function: from the result of the reading to
;; the plan that goes on.  A command is the list of its arguments, never a string for a shell.
;;
;; A script is a file that starts with these two lines, and is run by bin/giornata:
;;   #!/usr/bin/env giornata
;;   ;;; -*- lexical-binding: t -*-
;; and that ends with (sinopia-script-main #'its-plan).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)

;;;; The sum

(sinopia-defdata sinopia-effect
  (out text)                            ; on the standard output
  (say text)                            ; on the standard error
  (write path text)
  (read path k)                         ; K takes (ok TEXT) or (err REASON) and gives a plan
  (run argv k)                          ; K takes (ok OUTPUT) or (err REASON) and gives a plan
  (exit code))

;;;; The one eliminator, on a world given by three functions

(defun sinopia-effect--fold (plan state read write run emit)
  "Go through PLAN from STATE and give the list (OUT ERR CODE STATE).
The world is three functions: READ takes the state and a path and gives a
result; WRITE takes the state, a path and a text and gives the new state; RUN
takes the state and a list of arguments and gives a result.  EMIT is called
with `out' or `say' and the text, as each is printed.  The plan that a reading
goes on with comes before the rest; `exit' leaves the rest undone."
  (named-let next ((plan plan) (out "") (err "") (state state))
    (pcase plan
      ('nil (list out err 0 state))
      (`((out ,text) . ,rest)
       (funcall emit 'out text)
       (next rest (concat out text) err state))
      (`((say ,text) . ,rest)
       (funcall emit 'say text)
       (next rest out (concat err text) state))
      (`((write ,path ,text) . ,rest) (next rest out err (funcall write state path text)))
      (`((read ,path ,k) . ,rest)
       (next (append (funcall k (funcall read state path)) rest) out err state))
      (`((run ,argv ,k) . ,rest)
       (next (append (funcall k (funcall run state argv)) rest) out err state))
      (`((exit ,code) . ,_) (list out err code state))
      (_ (signal 'wrong-type-argument (list 'sinopia-effect (car-safe plan)))))))

(defun sinopia-effect-denote (plan &optional world)
  "What PLAN means in WORLD: the list (OUT ERR CODE FILES).  Nothing is touched.
WORLD is a plist: :files is an alist from paths to texts, and :commands an alist
from lists of arguments to the results they give.  FILES is the alist of the
files afterwards, sorted by path.  A file that is not there reads as
\(err (file-missing PATH)), a command with no answer as (err (no-answer ARGV))."
  (let ((commands (plist-get world :commands)))
    (sinopia-effect--fold
     plan
     (seq-sort-by #'car #'string< (plist-get world :files))
     (lambda (files path)
       (let ((file (assoc path files)))
         (if file (sinopia-ok (cdr file)) (sinopia-err (list 'file-missing path)))))
     (lambda (files path text)
       (seq-sort-by #'car #'string<
                    (cons (cons path text)
                          (seq-remove (lambda (file) (equal (car file) path)) files))))
     (lambda (_files argv)
       (let ((command (assoc argv commands)))
         (if command (cdr command) (sinopia-err (list 'no-answer argv)))))
     #'ignore)))

;;;; The effect

(defun sinopia-effect--read-file (_state path)
  "The text of the file PATH as a result; see `sinopia-effect-denote'."
  (if (file-regular-p path)
      (sinopia-ok (with-temp-buffer (insert-file-contents path) (buffer-string)))
    (sinopia-err (list 'file-missing path))))

(defun sinopia-effect--run-process (_state argv)
  "Run the command ARGV, a list of strings, with no shell and no input.
The result is (ok OUTPUT) if it exits with zero, (err (exit CODE ERROR)) if it
does not, and (err CONDITION) if it could not be started."
  (let ((errors (make-temp-file "sinopia-effect")))
    (unwind-protect
        (with-temp-buffer
          (pcase (sinopia-try
                  (lambda () (apply #'call-process (car argv) nil (list t errors) nil (cdr argv))))
            ('(ok 0) (sinopia-ok (buffer-string)))
            (`(ok ,code)
             (sinopia-err (list 'exit code (with-temp-buffer (insert-file-contents errors)
                                                             (buffer-string)))))
            (failed failed)))
      (delete-file errors))))

(defun sinopia-effect-perform (plan &optional emit)
  "Do PLAN to the world, from `default-directory': the list (OUT ERR CODE nil).
This is where files are read and written and commands are run, and only here.
What the plan prints is in OUT and ERR; it is also given to EMIT as it comes,
with `out' or `say' before it, so that what was printed before an error is not
lost."
  ;; ponytail: texts are UTF-8; bytes when a script needs them.
  (let ((coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (sinopia-effect--fold plan nil
                          #'sinopia-effect--read-file
                          (lambda (_state path text) (write-region text nil path nil 'silent) nil)
                          #'sinopia-effect--run-process
                          (or emit #'ignore))))

;;;; A script

(cl-defstruct (sinopia-script-input (:constructor sinopia-script-input (&key argv cwd))
                                    (:copier nil))
  "What a script may know before it reads anything, as a value.
ARGV is the list of its arguments and CWD the directory it was started in."
  (argv nil :read-only t)
  (cwd nil :read-only t))

(defvar sinopia-script-argv nil
  "The arguments of the script that `sinopia-script-run' is running.")

(defun sinopia-script--print (channel text)
  "Print TEXT on the standard output, or on the standard error if CHANNEL is `say'."
  (let ((coding-system-for-write 'utf-8-unix))
    (princ text (and (eq channel 'say) #'external-debugging-output))))

(defun sinopia-script--leave (code err)
  "Print ERR on the standard error and leave Emacs with CODE."
  (sinopia-script--print 'say err)
  (kill-emacs code))

(defun sinopia-script-main (plan)
  "Run a script: PLAN takes the input and gives the plan to do.
Emacs leaves with the code of the plan."
  (kill-emacs
   (nth 2 (sinopia-effect-perform
           (funcall plan (sinopia-script-input :argv sinopia-script-argv
                                               :cwd default-directory))
           #'sinopia-script--print))))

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
