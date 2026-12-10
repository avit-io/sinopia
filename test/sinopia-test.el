;;; sinopia-test.el --- The laws of Sinopia, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; Most of the tests here are not written: they are the laws of the cards and of the codecs,
;; made tests by `sinopia-law-ert'.  The others are the laws of the edits, and a few examples
;; where an example says more.
;;   emacs --batch -Q -L lisp -l test/sinopia-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'sinopia-edit)
(load (expand-file-name "../tools/good-parts.el" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(defconst sinopia-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The repository: this file is in its test/.")

;;;; Laws

(ert-deftest sinopia-law-finds-nothing-in-a-true-law ()
  (should (equal (sinopia-law-check
                  (sinopia-law 'plus-commutes "Addition commutes."
                               (list (sinopia-gen-integer) (sinopia-gen-integer))
                               (lambda (a b) (= (+ a b) (+ b a)))))
                 nil)))

(ert-deftest sinopia-law-finds-a-small-counterexample ()
  "The sizes grow from zero: the first number that is not below 3 is 3."
  (should (equal (sinopia-law-check
                  (sinopia-law 'all-small "Every natural is below 3."
                               (list (sinopia-gen-nat))
                               (lambda (n) (< n 3))))
                 '((3)))))

(ert-deftest sinopia-law-takes-an-error-as-a-failure ()
  (should (equal (sinopia-law-check
                  (sinopia-law 'car-of-anything "Everything has a car."
                               (list (sinopia-gen-element '(7)))
                               #'car))
                 '((7)))))

(ert-deftest sinopia-law-meets-the-same-cases-again ()
  (let ((gen (sinopia-gen-list (sinopia-gen-any))))
    (should (equal (sinopia-gen-run gen 42 9) (sinopia-gen-run gen 42 9)))))

;;;; Cards: the tests are the laws

(seq-do #'sinopia-law-ert (seq-mapcat #'sinopia-card-laws sinopia-cards))

(sinopia-defdata sinopia-test-shape
  (circle radius)
  (rect width height))

(seq-do #'sinopia-law-ert (sinopia-card-laws sinopia-test-shape))

(defun sinopia-test-area (shape)
  "The area of SHAPE, with pi taken as 3: the eliminator of every day is `pcase'."
  (pcase-exhaustive shape
    (`(circle ,radius) (* 3 radius radius))
    (`(rect ,width ,height) (* width height))))

(ert-deftest sinopia-data-is-a-list-and-pcase-eliminates-it ()
  (should (equal (sinopia-test-shape-circle 2) '(circle 2)))
  (should (equal (seq-map #'sinopia-test-area
                          (list (sinopia-test-shape-circle 2) (sinopia-test-shape-rect 2 5)))
                 '(12 10)))
  (should (equal (sinopia-case sinopia-test-shape (sinopia-test-shape-rect 2 5)
                               (lambda (radius) (* 3 radius radius))
                               #'*)
                 10)))

(ert-deftest sinopia-card-laws-are-five-for-two-constructors ()
  (should (equal (seq-map #'sinopia-law-name (sinopia-card-laws sinopia-test-shape))
                 '(sinopia-test-shape-circle-in sinopia-test-shape-circle-beta
                   sinopia-test-shape-rect-in sinopia-test-shape-rect-beta
                   sinopia-test-shape-eta))))

(ert-deftest sinopia-card-laws-see-a-wrong-card ()
  "A pair that leaves with car and cdr exchanged: beta says so, with a small case."
  (let* ((wrong (sinopia-card :name 'wrong
                              :pred #'consp
                              :intros (sinopia-card-intros sinopia-pair)
                              :split (lambda (pair) (list 0 (cdr pair) (car pair)))))
         (failed (seq-filter #'sinopia-law-check (sinopia-card-laws wrong))))
    (should (equal (seq-map #'sinopia-law-name failed) '(wrong-cons-beta wrong-eta)))))

(ert-deftest sinopia-eta-sees-a-value-no-introducer-built ()
  "A predicate that takes too much: eta leaves with a value the introducers never made."
  (let ((wide (sinopia-card :name (quote wide)
                            :pred #'always
                            :intros (sinopia-card-intros sinopia-null)
                            :split (lambda (_) (list 0)))))
    (should (equal (seq-map #'sinopia-law-name
                            (seq-filter #'sinopia-law-check (sinopia-card-laws wide)))
                   '(wide-eta)))))

(ert-deftest sinopia-string-is-made-of-characters ()
  "The raw byte that eta would not give back is not of the type; plain ASCII is."
  (should-not (funcall (sinopia-card-pred sinopia-string) "\300"))
  (should (funcall (sinopia-card-pred sinopia-string) (string-to-unibyte "abc")))
  (should (funcall (sinopia-card-pred sinopia-string) "è")))

(ert-deftest sinopia-predicates-keep-out-what-is-not-of-the-type ()
  (let ((shape (sinopia-card-pred sinopia-test-shape))
        (symbol (sinopia-card-pred sinopia-symbol)))
    (should (funcall shape '(circle 2)))
    (should-not (seq-some shape '(nil (circle) (circle 1 2) (circle . 2) (square 1))))
    (should (seq-every-p symbol '(foo nil)))
    (should-not (funcall symbol (make-symbol "foo")))))

(ert-deftest sinopia-defdata-laws-are-on-the-named-constructors ()
  (should (equal (seq-map (lambda (intro) (nth 2 intro)) (sinopia-card-intros sinopia-test-shape))
                 (list #'sinopia-test-shape-circle #'sinopia-test-shape-rect))))

(ert-deftest sinopia-case-wants-a-handler-for-each-introducer ()
  (should-error (sinopia-case sinopia-maybe nil #'list)))

(ert-deftest sinopia-maybe-keeps-a-nil-that-is-there ()
  (should (equal (sinopia-case sinopia-maybe (list nil) (lambda () 'nothing) #'list)
                 '(nil)))
  (should (equal (sinopia-case sinopia-maybe nil (lambda () 'nothing) #'list)
                 'nothing)))

(ert-deftest sinopia-try-makes-a-value-of-an-error ()
  (should (equal (sinopia-try (lambda () (+ 1 2))) '(ok 3)))
  (should (equal (sinopia-try (lambda () (car 7))) '(err (wrong-type-argument listp 7)))))

;;;; Codecs: the tests are the laws

(seq-do #'sinopia-law-ert (seq-mapcat #'sinopia-codec-laws sinopia-codecs))

(ert-deftest sinopia-codec-examples ()
  (should (equal (sinopia-codec-read sinopia-key "C-x C-f") '(ok [24 6])))
  (should (equal (sinopia-codec-show sinopia-key [24 6]) "C-x C-f"))
  ;; Showing normalizes: C-m is RET.
  (should (equal (sinopia-codec-show sinopia-key (key-parse "C-m")) "RET"))
  (should (equal (car (sinopia-codec-read sinopia-key "c-x")) 'err))
  (should (equal (sinopia-codec-read sinopia-path "/usr/share/") '(ok ("" "usr" "share" ""))))
  (should (equal (car (sinopia-codec-read sinopia-path "a//b")) 'err))
  (should (equal (sinopia-codec-read sinopia-argv "ls -l 'a b'") '(ok ("ls" "-l" "a b"))))
  (should (equal (sinopia-codec-show sinopia-argv '("ls" "a b" "")) "ls a\\ b ''")))

;;;; Edits

(defun sinopia-test--gen-parts (count)
  "A generator of (TEXT PART ...): COUNT edits of TEXT that do not clash."
  (sinopia-gen-bind
   (sinopia-gen-string)
   (lambda (text)
     (sinopia-gen-map
      (lambda (edit)
        (cons text
              (seq-map (lambda (k)
                         (remq nil (seq-map-indexed (lambda (r i) (and (= (% i count) k) r))
                                                    edit)))
                       (number-sequence 0 (1- count)))))
      (sinopia-gen-edit text)))))

(defun sinopia-test--then (result function)
  "RESULT if it is an err; otherwise FUNCTION of its value."
  (pcase result
    (`(ok ,value) (funcall function value))
    (_ result)))

(seq-do
 #'sinopia-law-ert
 (list
  (sinopia-law 'sinopia-edit-merge-none
               "The edit that changes nothing is neutral for merge."
               (list (sinopia-test--gen-parts 1))
               (pcase-lambda (`(,_ ,edit))
                 (and (equal (sinopia-edit-merge sinopia-edit-none edit) (sinopia-ok edit))
                      (equal (sinopia-edit-merge edit sinopia-edit-none) (sinopia-ok edit)))))
  (sinopia-law 'sinopia-edit-merge-commutes
               "Edits that do not clash merge, and the order does not matter."
               (list (sinopia-test--gen-parts 2))
               (pcase-lambda (`(,_ ,one ,other))
                 (and (eq (car (sinopia-edit-merge one other)) 'ok)
                      (equal (sinopia-edit-merge one other) (sinopia-edit-merge other one)))))
  (sinopia-law 'sinopia-edit-merge-associates
               "Merging three edits, it does not matter which two go first."
               (list (sinopia-test--gen-parts 3))
               (pcase-lambda (`(,_ ,a ,b ,c))
                 (equal (sinopia-test--then (sinopia-edit-merge a b)
                                            (lambda (ab) (sinopia-edit-merge ab c)))
                        (sinopia-test--then (sinopia-edit-merge b c)
                                            (lambda (bc) (sinopia-edit-merge a bc))))))
  (sinopia-law 'sinopia-edit-merge-refuses-a-clash
               "An edit that changes something does not merge with itself."
               (list (sinopia-test--gen-parts 1))
               (pcase-lambda (`(,_ ,edit))
                 (or (null edit) (eq (car (sinopia-edit-merge edit edit)) 'err))))
  (sinopia-law 'sinopia-edit-apply-is-faithful
               "Applying does to the buffer what the meaning does to the string.
Also in a narrowed buffer, and what is outside stays as it was."
               (list (sinopia-gen-bind
                      (sinopia-gen-string)
                      (lambda (text)
                        (sinopia-gen-map (lambda (edit) (list text edit))
                                         (sinopia-gen-edit text 3)))))
               (pcase-lambda (`(,text ,edit))
                 (with-temp-buffer
                   (insert "<<" text ">>")
                   (narrow-to-region 3 (+ 3 (length text)))
                   (sinopia-edit-apply edit)
                   (let ((meaning (sinopia-edit-denote edit text 3)))
                     (and (equal (buffer-string) meaning)
                          (= (point-min) 3)
                          (equal (progn (widen) (buffer-string))
                                 (concat "<<" meaning ">>")))))))
  (sinopia-law 'sinopia-edit-apply-is-one-undo
               "One step of undo gives back the text as it was."
               (list (sinopia-gen-bind
                      (sinopia-gen-string)
                      (lambda (text)
                        (sinopia-gen-map (lambda (edit) (list text edit))
                                         (sinopia-gen-edit text)))))
               (pcase-lambda (`(,text ,edit))
                 (with-temp-buffer
                   (buffer-enable-undo)
                   (insert text)
                   (undo-boundary)
                   (sinopia-edit-apply edit)
                   (primitive-undo 1 buffer-undo-list)
                   (equal (buffer-string) text))))))

(ert-deftest sinopia-edit-denote-examples ()
  (should (equal (sinopia-edit-denote sinopia-edit-none "abcd") "abcd"))
  (should (equal (sinopia-edit-denote (sinopia-edit 2 4 "X") "abcd") "aXd"))
  ;; Two edits far apart, given in the other order: the merge puts them in theirs.
  (should (equal (sinopia-test--then
                  (sinopia-edit-merge (sinopia-edit 5 5 "!") (sinopia-edit 1 2 "A"))
                  (lambda (edit) (sinopia-edit-denote edit "abcd")))
                 "Abcd!"))
  (should (equal (sinopia-edit-merge (sinopia-edit 1 3 "x") (sinopia-edit 2 4 "y"))
                 '(err (overlap (1 3 "x") (2 4 "y"))))))

(ert-deftest sinopia-edit-apply-is-all-or-nothing ()
  "A replacement out of the buffer: the error gets out, and the other has not been done."
  (with-temp-buffer
    (insert "abcd")
    (should-error (sinopia-edit-apply '((0 1 "X") (3 4 "Y"))))
    (should (equal (buffer-string) "abcd"))))

(ert-deftest sinopia-edit-apply-leaves-the-point-on-its-text ()
  (with-temp-buffer
    (insert "abcd")
    (goto-char 4)
    (sinopia-edit-apply (sinopia-edit 1 2 "AAA"))
    (should (equal (list (buffer-string) (char-after)) '("AAAbcd" ?d)))))

;;;; A command, from the reading to the effect

(defun sinopia-test-sort-lines-plan (snapshot)
  "The edit that sorts the lines of the region of SNAPSHOT, or of all its text."
  (pcase-let* ((start (sinopia-snapshot-start snapshot))
               (`(,beg . ,end) (or (sinopia-snapshot-region snapshot)
                                   (cons start (+ start (length (sinopia-snapshot-text snapshot)))))))
    (sinopia-edit beg end
                  (string-join (seq-sort #'string<
                                         (split-string (sinopia-snapshot-substring snapshot beg end)
                                                       "\n"))
                               "\n"))))

(defun sinopia-test-sort-lines ()
  "Sort the lines of the region, or of the buffer."
  (interactive "*")
  (sinopia-edit-command #'sinopia-test-sort-lines-plan))

(ert-deftest sinopia-a-plan-is-tested-without-a-buffer ()
  (let* ((text "x\npera\nmela\nuva\ny")
         (edit (sinopia-test-sort-lines-plan (sinopia-snapshot :text text :region '(3 . 16)))))
    (should (equal edit '((3 16 "mela\npera\nuva"))))
    (should (equal (sinopia-edit-denote edit text) "x\nmela\npera\nuva\ny"))))

(ert-deftest sinopia-a-command-is-its-plan-applied ()
  (with-temp-buffer
    (insert "pera\nmela\nuva")
    (sinopia-test-sort-lines)
    (should (equal (buffer-string) "mela\npera\nuva"))))

;;;; The good parts

(ert-deftest sinopia-keeps-to-the-good-parts ()
  "Sinopia is written in the subset of Emacs Lisp of tools/good-parts.el."
  (should (equal (sinopia-good-parts-check sinopia-test--root) nil)))

;;;; The book

(ert-deftest sinopia-libro-is-current ()
  "The answers written in the book (libro/*.org) are what Emacs answers now.
The examples are evaluated again in a clean Emacs (tools/libro.el); `make libro'
writes them back after a change."
  (let ((out (with-temp-buffer
               (list (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                   "--batch" "-Q"
                                   "-L" (expand-file-name "lisp" sinopia-test--root)
                                   "-l" (expand-file-name "tools/libro.el" sinopia-test--root)
                                   "-f" "sinopia-libro-check")
                     (buffer-string)))))
    (should (equal out (list 0 (cadr out))))
    (should (string-match-p "the book is current" (cadr out)))))

(provide 'sinopia-test)
;;; sinopia-test.el ends here
