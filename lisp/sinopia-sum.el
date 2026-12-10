;;; sinopia-sum.el --- The cards of the great sum: how one enters, how one leaves  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; An untyped language has one type, a great sum: null + cons + symbol + integer + string + ...
;; Emacs already has its tag, `cl-type-of'.  A card describes one part of the sum, or a view on
;; it, by the two things that make a type: the ways in (the introducers) and the way out (the
;; split, which says which introducer a value came from, and with which arguments).
;;
;; That the two are inverse is a law, and the laws are the same for every card, so they are
;; written once: `sinopia-card-laws'.  The eliminator is one for every card too:
;; `sinopia-case', a handler for each introducer.  Day to day the eliminator is `pcase', which
;; is already there; `sinopia-case' is the form the laws are stated on.
;;
;; The representation is the one of Bottega: a maybe is nil or a list of one element, a
;; constructor is the list (name argument ...).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)

;;;; Cards

(cl-defstruct (sinopia-card (:constructor sinopia-card) (:copier nil))
  "A type by its ways in and its way out.
PRED says whether a value is of the type.  INTROS is a list of introducers,
each a list (NAME GENS FUNCTION): FUNCTION builds a value from one argument for
each generator of GENS.  SPLIT takes a value of the type and gives
\(INDEX . ARGUMENTS): the introducer it came from, by position, and its
arguments."
  (name nil :read-only t)
  (pred nil :read-only t)
  (intros nil :read-only t)
  (split nil :read-only t))

(defun sinopia-case (card value &rest handlers)
  "Eliminate VALUE, of the type of CARD: one of HANDLERS for each introducer.
They are in the order of the introducers.  The handler of the introducer VALUE
came from is applied to its arguments."
  (pcase-let ((`(,index . ,arguments) (funcall (sinopia-card-split card) value)))
    (apply (nth index handlers) arguments)))

(defun sinopia-card-gen (card)
  "A generator of the values of CARD: whatever its introducers build."
  (sinopia-gen-one-of
   (seq-map (pcase-lambda (`(,_ ,gens ,function))
              (sinopia-gen-map (lambda (arguments) (apply function arguments))
                               (sinopia-gen-tuple gens)))
            (sinopia-card-intros card))))

(defun sinopia-card-laws (card)
  "The laws of CARD, a list: for each introducer membership and beta, then eta.
Membership: what an introducer builds is of the type.  Beta: leaving right after
entering gives back the introducer and its arguments.  Eta: entering again with
what one left with gives back the value."
  (let ((name (sinopia-card-name card))
        (split (sinopia-card-split card))
        (intros (sinopia-card-intros card)))
    (append
     (seq-mapcat
      #'identity
      (seq-map-indexed
       (pcase-lambda (`(,intro ,gens ,function) index)
         (list (sinopia-law (intern (format "%s-%s-in" name intro))
                            (format "What `%s' builds is a `%s'." intro name)
                            gens
                            (lambda (&rest arguments)
                              (funcall (sinopia-card-pred card) (apply function arguments))))
               (sinopia-law (intern (format "%s-%s-beta" name intro))
                            (format "Splitting what `%s' builds gives back its arguments." intro)
                            gens
                            (lambda (&rest arguments)
                              (equal (funcall split (apply function arguments))
                                     (cons index arguments))))))
       intros))
     (list (sinopia-law (intern (format "%s-eta" name))
                        (format "A `%s' is what its introducer builds from its split." name)
                        (list (sinopia-card-gen card))
                        (lambda (value)
                          (pcase-let ((`(,index . ,arguments) (funcall split value)))
                            (equal (apply (nth 2 (nth index intros)) arguments) value))))))))

;;;; The cards of what Emacs Lisp already has

(defconst sinopia-null
  (sinopia-card :name 'sinopia-null
                :pred #'null
                :intros (list (list 'nil nil (lambda () nil)))
                :split (lambda (_) (list 0)))
  "The type with one value, nil.
Nothing to say on the way in, nothing to learn on the way out.")

(defconst sinopia-pair
  (sinopia-card :name 'sinopia-pair
                :pred #'consp
                :intros (list (list 'cons (list (sinopia-gen-any) (sinopia-gen-any)) #'cons))
                :split (lambda (pair) (list 0 (car pair) (cdr pair))))
  "The pair: `cons' on the way in, `car' and `cdr' on the way out.")

(defconst sinopia-list
  (sinopia-card :name 'sinopia-list
                :pred #'proper-list-p
                :intros (list (list 'empty nil (lambda () nil))
                              (list 'cons
                                    (list (sinopia-gen-any) (sinopia-gen-list (sinopia-gen-any)))
                                    #'cons))
                :split (lambda (values) (if values (list 1 (car values) (cdr values)) (list 0))))
  "The list, a view on null and pair: empty, or an element before a list.")

(defconst sinopia-nat
  (sinopia-card :name 'sinopia-nat
                :pred #'natnump
                :intros (list (list 'zero nil (lambda () 0))
                              (list 'add1 (list (sinopia-gen-nat)) #'1+))
                :split (lambda (n) (if (zerop n) (list 0) (list 1 (1- n)))))
  "The natural number, a view on the integers as in Pie.
Zero, or one more than a natural.")

(defconst sinopia-maybe
  (sinopia-card :name 'sinopia-maybe
                :pred (lambda (value) (or (null value) (and (consp value) (null (cdr value)))))
                :intros (list (list 'nothing nil (lambda () nil))
                              (list 'just (list (sinopia-gen-any)) #'list))
                :split (lambda (maybe) (if maybe (list 1 (car maybe)) (list 0))))
  "The value that may be missing: nil, or a list of the one value.
So a nil that is there, (nil), is not the nil of nothing.")

(defconst sinopia-symbol
  (sinopia-card :name 'sinopia-symbol
                :pred (lambda (value)
                        (and (symbolp value) (eq value (intern-soft (symbol-name value)))))
                :intros (list (list 'intern
                                    (list (sinopia-gen-element '("a" "b" "foo" "nil" "t")))
                                    #'intern))
                :split (lambda (symbol) (list 0 (symbol-name symbol))))
  "The interned symbol: `intern' on the way in, `symbol-name' on the way out.
A symbol that is not interned has a name too, but the name does not give it
back.")

(defconst sinopia-string
  (sinopia-card :name 'sinopia-string
                :pred #'stringp
                :intros (list (list 'empty nil (lambda () ""))
                              (list 'cons
                                    (list (sinopia-gen-element "abc \nè") (sinopia-gen-string))
                                    (lambda (char string) (concat (string char) string))))
                :split (lambda (string)
                         (if (string-empty-p string)
                             (list 0)
                           (list 1 (aref string 0) (substring string 1)))))
  "The string as a list of characters: empty, or a character before a string.")

;;;; Sums of one's own

(defun sinopia-data (name constructors)
  "The card of the sum NAME with CONSTRUCTORS, each a list (TAG FIELD ...).
A value of the sum is the list (TAG ARGUMENT ...), as in Bottega.
ponytail: a field is generated as any value; give the fields generators when a
law needs to know more about them."
  (let ((tags (seq-map #'car constructors)))
    (sinopia-card
     :name name
     :pred (lambda (value)
             (and (proper-list-p value)
                  (let ((constructor (assq (car value) constructors)))
                    (and constructor (= (length value) (length constructor))))))
     :intros (seq-map (pcase-lambda (`(,tag . ,fields))
                        (list tag
                              (seq-map (lambda (_) (sinopia-gen-any)) fields)
                              (lambda (&rest arguments) (cons tag arguments))))
                      constructors)
     :split (lambda (value) (cons (seq-position tags (car value)) (cdr value))))))

(defmacro sinopia-defdata (name &rest constructors)
  "Define the sum NAME with CONSTRUCTORS, each (TAG FIELD ...).
Each constructor becomes the function NAME-TAG, which builds the list
\(TAG ARGUMENT ...), and NAME becomes a constant, the card of the sum.  This is the
only macro of Sinopia: it is here so that the constructors are functions with a
name, which can be looked up and found."
  (declare (indent 1))
  `(progn
     ,@(seq-map (pcase-lambda (`(,tag . ,fields))
                  `(defun ,(intern (format "%s-%s" name tag)) ,fields
                     ,(format "The `%s' of the sum `%s': the list %S."
                              tag name (cons tag (seq-map (lambda (field)
                                                            (intern (upcase (symbol-name field))))
                                                          fields)))
                     (list ',tag ,@fields)))
                constructors)
     (defconst ,name (sinopia-data ',name ',constructors)
       ,(format "The card of the sum `%s'." name))))

;;;; The result: a value, or the reason there is none

(defun sinopia-ok (value)
  "The result that went well, with its VALUE: the list (ok VALUE)."
  (list 'ok value))

(defun sinopia-err (reason)
  "The result that did not go well, with its REASON: the list (err REASON)."
  (list 'err reason))

(defconst sinopia-result
  (sinopia-card :name 'sinopia-result
                :pred (lambda (value)
                        (and (proper-list-p value) (= (length value) 2)
                             (memq (car value) '(ok err)) t))
                :intros (list (list 'ok (list (sinopia-gen-any)) #'sinopia-ok)
                              (list 'err (list (sinopia-gen-any)) #'sinopia-err))
                :split (lambda (result) (list (if (eq (car result) 'ok) 0 1) (cadr result))))
  "The result: (ok VALUE) or (err REASON).")

(defun sinopia-try (thunk)
  "Call THUNK and make a result of what happens.
An error does not get past here: it becomes (err CONDITION), a value like the
others."
  (condition-case condition
      (sinopia-ok (funcall thunk))
    (error (sinopia-err condition))))

(defconst sinopia-cards
  (list sinopia-null sinopia-pair sinopia-list sinopia-nat sinopia-maybe
        sinopia-symbol sinopia-string sinopia-result)
  "The cards that Sinopia gives.")

(provide 'sinopia-sum)
;;; sinopia-sum.el ends here
