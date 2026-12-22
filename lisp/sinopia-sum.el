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
;; With one type, entering checks nothing: `list' builds anything, and no one asks the
;; predicate.  What a compiler would check before running, here the eliminator checks while
;; running: that the value is of the type, that there is a handler for each introducer, that
;; each handler takes the arguments its introducer gives.  `sinopia-case' checks all three, each
;; time, and says which one failed as Emacs says it of `car': `wrong-type-argument',
;; `wrong-number-of-arguments'.  The law out says the first one.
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

(defun sinopia-case--takes (handler count)
  "Whether HANDLER can be called with COUNT arguments."
  (pcase-let ((`(,least . ,most) (func-arity handler)))
    (and (<= least count) (or (eq most 'many) (<= count most)))))

(defun sinopia-case (card value &rest handlers)
  "Eliminate VALUE, of the type of CARD: one of HANDLERS for each introducer.
They are in the order of the introducers.  The handler of the introducer VALUE
came from is applied to its arguments.

What a compiler would check before running is checked here, each time, before
anything is taken apart: a handler for each introducer, or an error; each
handler taking the arguments of its introducer, or `wrong-number-of-arguments';
VALUE of the type, or (wrong-type-argument CARD-NAME VALUE)."
  (let ((intros (sinopia-card-intros card)))
    (unless (= (length handlers) (length intros))
      (error "`%s' has %d introducers, and %d handlers were given"
             (sinopia-card-name card) (length intros) (length handlers)))
    (seq-mapn (pcase-lambda (`(,_ ,gens ,_) handler)
                (unless (sinopia-case--takes handler (length gens))
                  (signal 'wrong-number-of-arguments (list handler (length gens)))))
              intros handlers)
    (unless (funcall (sinopia-card-pred card) value)
      (signal 'wrong-type-argument (list (sinopia-card-name card) value)))
    (pcase-let ((`(,index . ,arguments) (funcall (sinopia-card-split card) value)))
      (apply (nth index handlers) arguments))))

(defun sinopia-card-gen (card)
  "A generator of the values of CARD: whatever its introducers build."
  (sinopia-gen-one-of
   (seq-map (pcase-lambda (`(,_ ,gens ,function))
              (sinopia-gen-map (lambda (arguments) (apply function arguments))
                               (sinopia-gen-tuple gens)))
            (sinopia-card-intros card))))

(defun sinopia-card-laws (card)
  "The laws of CARD, a list: for each introducer in and beta, then eta and out.
In: what an introducer builds is of the type.  Beta: eliminating with
`sinopia-case' right after entering gives back the introducer and its arguments.
Eta: entering again with what one left with gives back the value, and this for
any value the predicate takes, also one that no introducer built.  Out: a value
the predicate does not take is not eliminated: `sinopia-case' refuses it, as
`car' refuses a number, and no handler is called."
  (let* ((name (sinopia-card-name card))
         (pred (sinopia-card-pred card))
         (intros (sinopia-card-intros card))
         ;; A handler for each introducer, which says which one it is and what it was given.
         (tellers (seq-map-indexed (lambda (_ index) (lambda (&rest arguments) (cons index arguments)))
                                   intros)))
    (append
     (apply
      #'append
      (seq-map-indexed
       (pcase-lambda (`(,intro ,gens ,function) index)
         (list (sinopia-law (intern (format "%s-%s-in" name intro))
                            (format "What `%s' builds is a `%s'." intro name)
                            gens
                            (lambda (&rest arguments)
                              (funcall pred (apply function arguments))))
               (sinopia-law (intern (format "%s-%s-beta" name intro))
                            (format "Splitting what `%s' builds gives back its arguments." intro)
                            gens
                            (lambda (&rest arguments)
                              (equal (apply #'sinopia-case card (apply function arguments) tellers)
                                     (cons index arguments))))))
       intros))
     (list (sinopia-law (intern (format "%s-eta" name))
                        (format "A `%s' is what its introducer builds from its split." name)
                        (list (sinopia-gen-one-of (list (sinopia-card-gen card) (sinopia-gen-any))))
                        (lambda (value)
                          (or (not (funcall pred value))
                              (pcase-let ((`(,index . ,arguments)
                                           (apply #'sinopia-case card value tellers)))
                                (equal (apply (nth 2 (nth index intros)) arguments) value)))))
           (sinopia-law (intern (format "%s-out" name))
                        (format "What is not a `%s' is refused by the eliminator." name)
                        (list (sinopia-gen-any))
                        (lambda (value)
                          (or (funcall pred value)
                              (equal (condition-case condition
                                         (progn (apply #'sinopia-case card value tellers) 'eliminated)
                                       (wrong-type-argument condition))
                                     (list 'wrong-type-argument name value)))))))))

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
                ;; A unibyte string with a byte over 127 is not made of characters: `aref' gives
                ;; 192 for "\300", and (string 192) is another string.  Eta found it.
                :pred (lambda (value)
                        (and (stringp value) (equal value (string-to-multibyte value))))
                :intros (list (list 'empty nil (lambda () ""))
                              (list 'cons
                                    (list (sinopia-gen-element "abc \nè") (sinopia-gen-string))
                                    (lambda (char string) (concat (string char) string))))
                :split (lambda (string)
                         (if (string-empty-p string)
                             (list 0)
                           (list 1 (aref string 0) (substring string 1)))))
  "The string as a list of characters: empty, or a character before a string.
A unibyte string of raw bytes is not one.")

;;;; Sums of one's own

(defun sinopia-card-of (name pred gen)
  "The card NAME of the values that PRED takes, which GEN generates.
It has one way in, which is the value itself, and leaving gives it back: a type
that is a predicate and nothing more, as that of the texts or of the even
numbers.  PRED answers for any value, without an error.  It is what a field of a
sum is of: see `sinopia-data'."
  (sinopia-card :name name
                :pred pred
                :intros (list (list 'value (list gen) #'identity))
                :split (lambda (value) (list 0 value))))

(defun sinopia-data (name constructors &optional functions)
  "The card of the sum NAME with CONSTRUCTORS, each a list (TAG FIELD ...).
A value of the sum is the list (TAG ARGUMENT ...), as in Bottega.
FUNCTIONS, one for each constructor, are the introducers; without them each
builds its list.
A FIELD is a name, and then it is any value; or a list (NAME CARD), and then it
is of the type of CARD: the predicate of the sum asks it of the predicate of
CARD, and it is generated as CARD generates.  So who leaves the sum by
`sinopia-case' is refused a value with a field that is not of its type."
  (let ((tags (seq-map #'car constructors))
        (card-of (lambda (field) (and (consp field) (nth 1 field)))))
    (sinopia-card
     :name name
     :pred (lambda (value)
             (and (proper-list-p value)
                  (let ((constructor (assq (car value) constructors)))
                    (and constructor
                         (= (length value) (length constructor))
                         (seq-every-p #'identity
                                      (seq-mapn (lambda (field argument)
                                                  (let ((card (funcall card-of field)))
                                                    (or (not card)
                                                        (and (funcall (sinopia-card-pred card) argument)
                                                             t))))
                                                (cdr constructor) (cdr value)))))))
     :intros (seq-map-indexed
              (pcase-lambda (`(,tag . ,fields) index)
                (list tag
                      (seq-map (lambda (field)
                                 (let ((card (funcall card-of field)))
                                   (if card (sinopia-card-gen card) (sinopia-gen-any))))
                               fields)
                      (or (nth index functions) (lambda (&rest arguments) (cons tag arguments)))))
              constructors)
     :split (lambda (value) (cons (seq-position tags (car value)) (cdr value))))))

(defmacro sinopia-defdata (name &rest constructors)
  "Define the sum NAME with CONSTRUCTORS, each (TAG FIELD ...).
Each constructor becomes the function NAME-TAG, which builds the list
\(TAG ARGUMENT ...), and NAME becomes a constant, the card of the sum.  A FIELD
is a name, or (NAME CARD) with CARD a form that gives the card it is of: see
`sinopia-data'.  It is a macro so that the constructors are functions with a
name, which can be looked up and found."
  (declare (indent 1))
  (let ((field-name (lambda (field) (if (consp field) (car field) field))))
    `(progn
       ,@(seq-map (pcase-lambda (`(,tag . ,fields))
                    (let ((names (seq-map field-name fields)))
                      `(defun ,(intern (format "%s-%s" name tag)) ,names
                         ,(format "The `%s' of the sum `%s'.\nIt is the list %S."
                                  tag name (cons tag (seq-map (lambda (field)
                                                                (intern (upcase (symbol-name field))))
                                                              names)))
                         (list ',tag ,@names))))
                  constructors)
       (defconst ,name
         (sinopia-data ',name
                       (list ,@(seq-map (pcase-lambda (`(,tag . ,fields))
                                          `(list ',tag
                                                 ,@(seq-map (lambda (field)
                                                              (pcase field
                                                                (`(,field ,card) `(list ',field ,card))
                                                                (_ `',field)))
                                                            fields)))
                                        constructors))
                       (list ,@(seq-map (lambda (constructor)
                                          `#',(intern (format "%s-%s" name (car constructor))))
                                        constructors)))
         ,(format "The card of the sum `%s'." name)))))

;;;; The result: a value, or the reason there is none

(defun sinopia-ok (value)
  "The result that went well, with its VALUE: the list (ok VALUE)."
  (list 'ok value))

(defun sinopia-err (reason)
  "The result that did not go well, with its REASON: the list (err REASON)."
  (list 'err reason))

(defconst sinopia-result
  (sinopia-data 'sinopia-result '((ok value) (err reason)) (list #'sinopia-ok #'sinopia-err))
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
