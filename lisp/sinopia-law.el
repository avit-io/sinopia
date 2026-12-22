;;; sinopia-law.el --- Laws as values, checked on generated cases  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A law is a value: a name, what it says, the generators of its arguments, and a property that
;; has to hold for whatever they generate.  It is introduced by `sinopia-law' and eliminated by
;; `sinopia-law-check', which answers with a counterexample or with nothing.
;;
;; A generator is a function of a seed and a size, and nothing else: no global random state is
;; read or written, so the same law meets the same cases at every run, and a generator is as
;; pure as what it generates.  The size grows from zero, so the first counterexample found is
;; already a small one.
;;
;; A law that holds has held on its cases, and on no others: `sinopia-law-tally' says which they
;; were, by the classes one cares about.
;; ponytail: no shrinking; add it when a counterexample is too large to read.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'ert)

;;;; Generators: Gen A = seed, size -> A

(defun sinopia-gen--mix (seed)
  "SEED with its bits mixed, on 60 bits: near seeds give far ones.
It is a step of splitmix64, by Sebastiano Vigna, on fewer bits: a sum, and then
a shift folded on itself and a product, twice, and a shift.  Each can be undone,
so no two seeds give the same."
  (let* ((mask (1- (ash 1 60)))
         (sum (logand (+ seed #x9e3779b97f4a7c15) mask))
         (one (logand (* (logxor sum (ash sum -30)) #xbf58476d1ce4e5b9) mask))
         (two (logand (* (logxor one (ash one -27)) #x94d049bb133111eb) mask)))
    (logxor two (ash two -31))))

(defun sinopia-gen--next (seed k)
  "A new seed from SEED, the K-th of those it gives.
They say nothing of one another.  Mixed they have to be: with a sum and a
product alone they would be a constant apart, and what is generated from one
would say what is generated from the next."
  (sinopia-gen--mix (+ (sinopia-gen--mix seed) k)))

(defun sinopia-gen--below (seed n)
  "A number from zero up to N excluded, chosen by SEED."
  (% (sinopia-gen--next seed 0) n))

(defun sinopia-gen-run (gen seed size)
  "The value that GEN generates for SEED at SIZE."
  (funcall gen seed size))

(defun sinopia-gen-element (values)
  "A generator of one of VALUES."
  (lambda (seed _size) (seq-elt values (sinopia-gen--below seed (seq-length values)))))

(defun sinopia-gen-nat ()
  "A generator of the natural numbers up to the size."
  (lambda (seed size) (sinopia-gen--below seed (1+ size))))

(defun sinopia-gen-integer ()
  "A generator of the integers between minus the size and the size."
  (lambda (seed size) (- (sinopia-gen--below seed (1+ (* 2 size))) size)))

(defun sinopia-gen-map (function gen)
  "A generator of FUNCTION applied to what GEN generates."
  (lambda (seed size) (funcall function (sinopia-gen-run gen seed size))))

(defun sinopia-gen-bind (gen function)
  "A generator that depends on a generated value.
FUNCTION takes what GEN generates and gives the generator to go on with."
  (lambda (seed size)
    (sinopia-gen-run (funcall function (sinopia-gen-run gen (sinopia-gen--next seed 1) size))
                     (sinopia-gen--next seed 2)
                     size)))

(defun sinopia-gen-tuple (gens)
  "A generator of lists, one element from each of GENS in order."
  (lambda (seed size)
    (seq-map-indexed (lambda (gen k) (sinopia-gen-run gen (sinopia-gen--next seed k) size))
                     gens)))

(defun sinopia-gen-one-of (gens)
  "A generator that generates as one of GENS does."
  (lambda (seed size)
    (sinopia-gen-run (seq-elt gens (sinopia-gen--below seed (seq-length gens)))
                     (sinopia-gen--next seed 1)
                     size)))

(defun sinopia-gen-list (gen)
  "A generator of lists of what GEN generates, no longer than the size."
  (lambda (seed size)
    (seq-map (lambda (k) (sinopia-gen-run gen (sinopia-gen--next seed (1+ k)) size))
             (number-sequence 1 (sinopia-gen--below seed (1+ size))))))

(defun sinopia-gen-string (&optional alphabet)
  "A generator of strings over ALPHABET, no longer than the size.
Without ALPHABET: a few letters, a space, a newline and a letter outside ASCII."
  (sinopia-gen-map #'concat
                   (sinopia-gen-list (sinopia-gen-element (or alphabet "abc \nè")))))

(defun sinopia-gen-symbol ()
  "A generator of a few interned symbols, nil among them."
  (sinopia-gen-element '(a b c foo nil t)))

(defun sinopia-gen-any ()
  "A generator of values of several types: any value of the great sum.
Numbers, strings, symbols, and lists of these, smaller as they nest."
  (lambda (seed size)
    (sinopia-gen-run
     (sinopia-gen-one-of
      (append (list (sinopia-gen-integer) (sinopia-gen-string) (sinopia-gen-symbol))
              (and (> size 0)
                   (list (lambda (inner _)
                           (sinopia-gen-run (sinopia-gen-list (sinopia-gen-any))
                                            inner (/ size 3)))))))
     seed size)))

;;;; Laws

(cl-defstruct (sinopia-law (:constructor sinopia-law (name doc gens prop)) (:copier nil))
  "A law: PROP holds for whatever GENS generate.
NAME is a symbol, DOC says the law in words, GENS is a list of generators, and
PROP takes one argument from each of them."
  (name nil :read-only t)
  (doc nil :read-only t)
  (gens nil :read-only t)
  (prop nil :read-only t))

(defconst sinopia-law-max-size 16
  "The size of the last case that `sinopia-law-check' tries.")

(defun sinopia-law--holds-p (law arguments)
  "Whether LAW holds for ARGUMENTS.
A property that signals an error does not hold."
  (condition-case nil
      (and (apply (sinopia-law-prop law) arguments) t)
    (error nil)))

(defun sinopia-law--case (gen k cases)
  "The K-th of CASES cases that GEN generates for a law: its arguments."
  (sinopia-gen-run gen (sinopia-gen--next k 0) (/ (* k sinopia-law-max-size) cases)))

(defun sinopia-law-check (law &optional cases)
  "Try LAW on CASES generated cases, a hundred if not given.
The answer is nil if it held on all of them; otherwise a list of one element,
the arguments of the first case where it did not."
  (let ((cases (or cases 100))
        (gen (sinopia-gen-tuple (sinopia-law-gens law))))
    (named-let next ((k 0))
      (and (< k cases)
           (let ((arguments (sinopia-law--case gen k cases)))
             (if (sinopia-law--holds-p law arguments)
                 (next (1+ k))
               (list arguments)))))))

(defun sinopia-law-tally (law classify &optional cases)
  "How many of the cases that `sinopia-law-check' tries of LAW are of each class.
CLASSIFY takes the arguments of a case and gives the list of its classes, any
values.  The answer is an alist from the classes to the number of their cases,
the most common first; a case counts once in a class.  A class that never
comes is not there: on it the law says nothing, and is green."
  (let* ((cases (or cases 100))
         (gen (sinopia-gen-tuple (sinopia-law-gens law)))
         (classes (seq-mapcat (lambda (k)
                                (seq-uniq (apply classify (sinopia-law--case gen k cases))))
                              (number-sequence 0 (1- cases)))))
    (seq-sort-by #'cdr #'>
                 (seq-map (pcase-lambda (`(,class . ,found)) (cons class (length found)))
                          (seq-group-by #'identity classes)))))

(defun sinopia-law-ert (law)
  "Make LAW a test of ERT, with the name of the law.
The test fails with the counterexample."
  (ert-set-test (sinopia-law-name law)
                (make-ert-test
                 :name (sinopia-law-name law)
                 :documentation (sinopia-law-doc law)
                 :body (lambda ()
                         (pcase (sinopia-law-check law)
                           (`(,arguments)
                            (ert-fail (list (sinopia-law-name law)
                                            :counterexample arguments))))))))

(provide 'sinopia-law)
;;; sinopia-law.el ends here
