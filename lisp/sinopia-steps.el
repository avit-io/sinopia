;;; sinopia-steps.el --- Plans that give a value  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A plan says what is done.  Steps say what is done and give a value to what follows: they
;; are a function from what follows, a function from the value to a plan, to a plan.  Nothing is
;; done until the plan is.
;;
;;   (sinopia-steps-use (sinopia-steps-effect #'sinopia-effect-read "notes")
;;                      (lambda (text)
;;                        (sinopia-steps-use (sinopia-steps-of (list (sinopia-effect-out "read\n")))
;;                                           (lambda (_) (sinopia-steps-done text)))))
;;
;; `sinopia-steps-use' does some steps, and gives their value to a function that says the steps
;; that follow.  What ends them is `sinopia-steps-done', that gives a value and does nothing, or
;; `sinopia-steps-fail', that says why and leaves.  They are functions, and an `if' or a `cond'
;; whose branches are steps is a step.
;;
;; The laws are those of a monad, done and use (in the tests): done then use is the
;; function applied; use then done is the steps themselves; two uses nest either way.

;;; Code:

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

(provide 'sinopia-steps)
;;; sinopia-steps.el ends here
