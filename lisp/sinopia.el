;;; sinopia.el --- Emacs Lisp read by its ways in and its ways out  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: lisp, extensions
;; URL: https://github.com/avit-io/sinopia

;;; Commentary:
;; The door of the package: it requires the four parts, so that (require 'sinopia) is enough.
;;
;; - `sinopia-law': laws as values, checked on generated cases
;; - `sinopia-sum': the cards of the great sum, how one enters and how one leaves
;; - `sinopia-codec': in place of strings that mean something
;; - `sinopia-edit': the effect as a value, and the one place where it happens

;;; Code:

(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'sinopia-edit)

(provide 'sinopia)
;;; sinopia.el ends here
