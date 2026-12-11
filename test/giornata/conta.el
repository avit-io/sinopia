#!/usr/bin/env giornata
;;; conta.el --- Count the lines that say TODO, file by file  -*- lexical-binding: t; -*-

;;; Commentary:
;; The example of a script: a plan, which the tests take with `sinopia-effect-denote', and one
;; line at the end that does it.
;;   bin/giornata test/giornata/conta.el FILE...

;;; Code:

(require 'seq)
(require 'sinopia-codec)
(require 'sinopia-effect)

(defun conta-file (file)
  "The plan that prints how many lines of FILE say TODO."
  (sinopia-effect-read
   file
   (lambda (read)
     (pcase read
       (`(ok ,text)
        (pcase (sinopia-codec-read sinopia-lines text)
          (`(ok ,lines)
           (list (sinopia-effect-out
                  (format "%d %s\n"
                          (seq-count (lambda (line) (string-search "TODO" line)) lines)
                          file))))
          (_ (list (sinopia-effect-say (format "%s: the last line does not end\n" file))
                   (sinopia-effect-exit 1)))))
       (_ (list (sinopia-effect-say (format "%s: cannot be read\n" file))
                (sinopia-effect-exit 1)))))))

(defun conta-plan (input)
  "The plan of the script, from INPUT: one count for each file among the arguments."
  (pcase (sinopia-script-input-argv input)
    ('nil (list (sinopia-effect-say "usage: conta FILE...\n") (sinopia-effect-exit 2)))
    (files (seq-map #'conta-file files))))

(sinopia-script-main #'conta-plan)
;;; conta.el ends here
