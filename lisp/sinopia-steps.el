;;; sinopia-steps.el --- Plans that give a value, a step a line  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A plan says what is done.  Steps say what is done and give a value to what follows: they
;; are a function from what follows, a function from the value to a plan, to a plan.  Until
;; they are told what follows nothing is built, and nothing is done until the plan is.
;;
;;   (sinopia-steps
;;     (use text (sinopia-steps-effect #\='sinopia-effect-read "notes"))
;;     (use _    (sinopia-steps-of (list (sinopia-effect-out "read\n"))))
;;     (done text))
;;
;; Each line but the last is (use NAME STEPS): NAME is the value of STEPS for the lines that
;; follow, and `_' is none.  It is `use' of Gleam, a step a line and nothing nested.  The last
;; line is the steps that end them: (done VALUE) gives a value and does nothing, (fail TEXT)
;; says why and leaves, and a call of a function that gives steps goes on with those.  The rest
;; is Lisp: an `if' or a `cond' whose branches are steps is a step.
;;
;; The laws are those of a monad, `done' and `use' (in the tests): done then use is the
;; function applied; use then done is the steps themselves; two uses nest either way.

;;; Code:

(require 'cl-lib)
(require 'sinopia-sum)
(require 'sinopia-effect)

(defun sinopia-steps-done (value)
  "The steps that give VALUE, and do nothing."
  (lambda (k) (funcall k value)))

(defun sinopia-steps-fail (text &optional code)
  "The steps that say TEXT and leave with CODE, or 1: nothing follows them."
  (lambda (_) (list (sinopia-effect-say (concat text "\n")) (sinopia-effect-exit (or code 1)))))

(defun sinopia-steps-use (steps function)
  "The steps that do STEPS, and then the steps that FUNCTION makes of their value."
  (lambda (k) (funcall steps (lambda (value) (funcall (funcall function value) k)))))

(defun sinopia-steps-effect (effect &rest arguments)
  "The steps of one EFFECT that reads, with ARGUMENTS: they give its result.
EFFECT is a constructor that takes a continuation last, as `sinopia-effect-ask'."
  (lambda (k) (list (apply effect (append arguments (list k))))))

(defun sinopia-steps-of (plan)
  "The steps that do PLAN and give nil."
  (lambda (k) (append plan (funcall k nil))))

(defun sinopia-steps-plan (steps)
  "The plan of STEPS, with nothing that follows them."
  (funcall steps #'ignore))

(defun sinopia-steps--chain (body)
  "The expression of the steps of BODY: see `sinopia-steps'."
  (pcase body
    (`(,last) last)
    (`((use ,(and name (pred symbolp)) ,steps) . ,rest)
     `(sinopia-steps-use ,steps (lambda (,name) ,(sinopia-steps--chain rest))))
    (_ (error "sinopia-steps: each line but the last is (use NAME STEPS): %S" (car body)))))

(defmacro sinopia-steps (&rest body)
  "The steps of BODY: lines (use NAME STEPS), and last the steps that end them.
In BODY, (done VALUE) and (fail TEXT [CODE]) are steps: see the commentary.
No line is built before the plan is asked for, and each only when the one
before has given its value."
  (let ((k (make-symbol "k")))
    `(lambda (,k)
       (funcall (cl-flet ((done (value) (sinopia-steps-done value))
                          (fail (text &optional code) (sinopia-steps-fail text code)))
                  ,(sinopia-steps--chain body))
                ,k))))

(provide 'sinopia-steps)
;;; sinopia-steps.el ends here
