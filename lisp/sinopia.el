;;; sinopia.el --- Emacs Lisp read by its ways in and its ways out  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: lisp, extensions
;; URL: https://github.com/avit-io/sinopia

;;; Commentary:
;; The door of the package: it requires the seven parts, so that (require 'sinopia) is enough.
;;
;; - `sinopia-law': laws as values, checked on generated cases
;; - `sinopia-sum': the cards of the great sum, how one enters and how one leaves
;; - `sinopia-codec': in place of strings that mean something
;; - `sinopia-edit': the effect as a value, and the one place where it happens
;; - `sinopia-plan': a script is a plan, and a plan is a value
;; - `sinopia-effect': the one place that does a plan
;; - `sinopia-steps': plans that give a value, a step a line

;;; Code:

(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'sinopia-edit)
(require 'sinopia-plan)
(require 'sinopia-effect)
(require 'sinopia-steps)

(provide 'sinopia)
;;; sinopia.el ends here
