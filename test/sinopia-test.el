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
(require 'sinopia-effect)
(require 'sinopia-steps)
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

(ert-deftest sinopia-law-tally-says-which-cases-came ()
  "The cases are those of `sinopia-law-check', and a class that never comes is not there."
  (let ((law (sinopia-law 'below-a-thousand "Every natural is below 1000."
                          (list (sinopia-gen-nat))
                          (lambda (n) (< n 1000)))))
    (should (equal (sinopia-law-check law) nil))
    (should (equal (sinopia-law-tally law (lambda (n) (list 'any (if (< n 1000) 'small 'large) 'any)))
                   '((any . 100) (small . 100))))
    (should (equal (sinopia-law-tally law #'list 1) '((0 . 1))))
    ;; What it counts is what the law meets, in the same number of cases.
    (let ((met nil))
      (sinopia-law-check (sinopia-law 'meets "" (list (sinopia-gen-nat)) (lambda (n) (push n met) t)) 40)
      (should (equal (apply #'+ (seq-map #'cdr (sinopia-law-tally law #'list 40))) 40))
      (should (seq-set-equal-p (seq-map #'car (sinopia-law-tally law #'list 40)) met)))))

;; What a generator makes of parts: the parts say nothing of one another.  Otherwise some cases
;; never come, and a law that is false on them is green.

(defun sinopia-test--rarest (pair n m)
  "How often the rarest of the N by M pairs comes, of a hundred times it should.
PAIR generates a list of two numbers, below N and below M."
  (let ((counts (seq-group-by #'identity
                              (seq-map (lambda (seed)
                                         (pcase-let ((`(,a ,b) (sinopia-gen-run pair seed 16)))
                                           (+ (* a m) b)))
                                       (number-sequence 0 (1- (* 100 n m)))))))
    (if (< (length counts) (* n m))
        0
      (seq-min (seq-map (lambda (group) (length (cdr group))) counts)))))

(defun sinopia-test--below (n)
  "A generator of the numbers below N."
  (sinopia-gen-element (number-sequence 0 (1- n))))

(defun sinopia-test--rare-pairs (pair)
  "Where a pair is rare, or never comes: each (N M APART).
PAIR takes them and gives the generator: two numbers, below N and below M, of
parts that are APART."
  (seq-mapcat (pcase-lambda (`(,n ,m))
                (seq-keep (lambda (apart)
                            (and (< (sinopia-test--rarest (funcall pair n m apart) n m) 50)
                                 (list n m apart)))
                          '(1 2 3)))
              '((2 2) (2 8) (4 4) (3 5) (4 6))))

(ert-deftest sinopia-gen-tuple-gives-every-pair ()
  "Of two parts of a tuple, near or far, every pair comes, and none is rare."
  (should (equal (sinopia-test--rare-pairs
                  (lambda (n m apart)
                    (sinopia-gen-map (lambda (parts) (list (car parts) (nth apart parts)))
                                     (sinopia-gen-tuple (cons (sinopia-test--below n)
                                                              (make-list 3 (sinopia-test--below m)))))))
                 nil)))

(ert-deftest sinopia-gen-list-gives-every-pair ()
  "Of two elements of a list, near or far, every pair comes, and none is rare."
  (should (equal (sinopia-test--rare-pairs
                  (lambda (n m apart)
                    (let ((all (sinopia-gen-list (sinopia-test--below (* n m)))))
                      ;; A list that is long enough: it is asked of the elements, not of the length.
                      (lambda (seed size)
                        (named-let next ((k 0))
                          (let ((some (sinopia-gen-run all (+ (* seed 1000) k) size)))
                            (if (> (length some) apart)
                                (list (% (car some) n) (% (nth apart some) m))
                              (next (1+ k)))))))))
                 nil)))

(ert-deftest sinopia-gen-bind-gives-every-pair ()
  "Of what a generator gives and what comes of it, every pair comes, and none is rare."
  (should (equal (sinopia-test--rare-pairs
                  (lambda (n m _)
                    (sinopia-gen-bind (sinopia-test--below n)
                                      (lambda (a) (sinopia-gen-map (lambda (b) (list a b))
                                                                   (sinopia-test--below m))))))
                 nil)))

(ert-deftest sinopia-gen-one-of-gives-every-pair ()
  "Of which generator is taken and what it gives, every pair comes, and none is rare."
  (should (equal (sinopia-test--rare-pairs
                  (lambda (n m _)
                    (sinopia-gen-one-of
                     (seq-map (lambda (a) (sinopia-gen-map (lambda (b) (list a b))
                                                           (sinopia-test--below m)))
                              (number-sequence 0 (1- n))))))
                 nil)))

(ert-deftest sinopia-law-cases-are-not-the-same ()
  "The first cases of a law too: no seed gives itself, which would give one case for all parts."
  (let* ((seen nil)
         (law (sinopia-law 'any "Nothing."
                           (make-list 4 (sinopia-test--below 1000))
                           (lambda (&rest parts) (setq seen (cons parts seen)) t))))
    (sinopia-law-check law)
    (should (equal (length (seq-uniq seen)) 100))
    (should (seq-every-p (lambda (parts) (> (length (seq-uniq parts)) 1)) seen))))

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

;; A field of a sum may be of a type, and a type is a card.

(defconst sinopia-test-even
  (sinopia-card-of 'sinopia-test-even
                   (lambda (value) (and (integerp value) (zerop (% value 2))))
                   (sinopia-gen-map (lambda (n) (* 2 n)) (sinopia-gen-integer)))
  "The even numbers: a card made of a predicate and of what generates its values.")

(sinopia-defdata sinopia-test-entry
  (done (text sinopia-string))
  (open (text sinopia-string) (times sinopia-test-even) note))

(seq-do #'sinopia-law-ert
        (append (sinopia-card-laws sinopia-test-even) (sinopia-card-laws sinopia-test-entry)))

(ert-deftest sinopia-a-field-of-a-sum-is-of-its-card ()
  ;; Entering checks nothing, as ever: the constructor builds its list.
  (should (equal (sinopia-test-entry-open "a" 2 'x) '(open "a" 2 x)))
  (should (equal (sinopia-test-entry-open 3 "no" nil) '(open 3 "no" nil)))
  ;; The predicate asks each field of its card; a field with no card is any value.
  (should (equal (seq-map (sinopia-card-pred sinopia-test-entry)
                          '((open "a" 2 x) (open "a" 2 nil) (open 3 2 x) (open "a" 3 x) (open "a" "2" x)
                            (done "a") (done 3) (done a)))
                 '(t t nil nil nil t nil nil)))
  ;; So leaving checks them: the eliminator refuses a field that is not of its type.
  (should (equal (condition-case condition
                     (sinopia-case sinopia-test-entry '(done 3) #'identity #'list)
                   (wrong-type-argument condition))
                 '(wrong-type-argument sinopia-test-entry (done 3))))
  ;; And what is generated has its fields of their cards.
  (should (equal (sinopia-law-check
                  (sinopia-law 'fields "" (list (sinopia-card-gen sinopia-test-entry))
                               (lambda (entry)
                                 (pcase-exhaustive entry
                                   (`(done ,text) (stringp text))
                                   (`(open ,text ,times ,_)
                                    (and (stringp text) (integerp times) (zerop (% times 2))))))))
                 nil))
  ;; A card of a predicate has one way in, the value itself.
  (should (equal (sinopia-case sinopia-test-even 4 #'list) '(4)))
  (should-error (sinopia-case sinopia-test-even 3 #'list) :type 'wrong-type-argument))

(ert-deftest sinopia-card-laws-are-six-for-two-constructors ()
  (should (equal (seq-map #'sinopia-law-name (sinopia-card-laws sinopia-test-shape))
                 '(sinopia-test-shape-circle-in sinopia-test-shape-circle-beta
                   sinopia-test-shape-rect-in sinopia-test-shape-rect-beta
                   sinopia-test-shape-eta sinopia-test-shape-out))))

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

(sinopia-defdata sinopia-test-garzone-in-a-space
  (garzone id agent space channel conversation))

(ert-deftest sinopia-defdata-constructors-say-what-they-build ()
  "Their documentation is a sentence and then the list, and Emacs wants no line over 80."
  (let ((doc (documentation #'sinopia-test-garzone-in-a-space-garzone t)))
    (should (string-search "(garzone ID AGENT SPACE CHANNEL CONVERSATION)" doc))
    (should (seq-every-p (lambda (line) (<= (length line) 80)) (split-string doc "\n")))
    (should (string-suffix-p "." (car (split-string doc "\n"))))))

(ert-deftest sinopia-defdata-laws-are-on-the-named-constructors ()
  (should (equal (seq-map (lambda (intro) (nth 2 intro)) (sinopia-card-intros sinopia-test-shape))
                 (list #'sinopia-test-shape-circle #'sinopia-test-shape-rect))))

(ert-deftest sinopia-case-wants-a-handler-for-each-introducer ()
  (should-error (sinopia-case sinopia-maybe nil #'list)))

(ert-deftest sinopia-case-checks-what-a-compiler-would ()
  "With one type, the check moves to the eliminator: membership, cover, arity."
  (let ((area (list (lambda (radius) (* 3 radius radius)) #'*)))
    (should (equal (should-error (apply #'sinopia-case sinopia-test-shape '(square 1) area)
                                 :type 'wrong-type-argument)
                   '(wrong-type-argument sinopia-test-shape (square 1))))
    (should-error (apply #'sinopia-case sinopia-test-shape '(circle 1 2) area)
                  :type 'wrong-type-argument)
    (should-error (sinopia-case sinopia-test-shape '(circle 1) (lambda () 0) #'*)
                  :type 'wrong-number-of-arguments)
    (should (equal (should-error (sinopia-case sinopia-nat -3 (lambda () 'zero) #'list)
                                 :type 'wrong-type-argument)
                   '(wrong-type-argument sinopia-nat -3)))))

(ert-deftest sinopia-out-sees-a-predicate-that-is-not-total ()
  "A predicate that fails on what is not a number: the eliminator cannot refuse
it, it breaks.  Out says so; the other laws see only numbers."
  (let ((partial (sinopia-card :name 'partial
                               :pred (lambda (n) (>= n 0))
                               :intros (sinopia-card-intros sinopia-nat)
                               :split (sinopia-card-split sinopia-nat))))
    (should (equal (seq-map #'sinopia-law-name
                            (seq-filter #'sinopia-law-check (sinopia-card-laws partial)))
                   '(partial-eta partial-out)))))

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
  (should (equal (sinopia-codec-show sinopia-argv '("ls" "a b" "")) "ls a\\ b ''"))
  (should (equal (sinopia-codec-read sinopia-lines "a\n\nb\n") '(ok ("a" "" "b"))))
  (should (equal (car (sinopia-codec-read sinopia-lines "a\nb")) 'err)))

(defconst sinopia-test--deep "/r/c/d/e/f/g/h/i/j/k/l/m/"
  "A directory deep enough that no path of the tests climbs out of it to the root.
Its names are not those of the paths: so two paths are the same file from
there only if they are from anywhere.")

(defun sinopia-test--file (path)
  "The file that Emacs opens for PATH from `sinopia-test--deep'; nil at its borders.
The borders are its own: a name that begins with two slashes, which POSIX lets
mean something else, and one that climbs above the root."
  (let ((file (expand-file-name path sinopia-test--deep)))
    (and (not (string-prefix-p "//" path))
         (not (string-match-p "\\`//\\|\\`/\\.\\.\\(/\\|\\'\\)" file))
         file)))

(defun sinopia-test--gen-path ()
  "A generator of paths: names, dots and nothing, with slashes between."
  (sinopia-gen-map (lambda (names) (string-join names "/"))
                   (sinopia-gen-list (sinopia-gen-element '("a" "b" "." ".." "" "a" "b")))))

(defconst sinopia-test--path-normal
  (sinopia-law 'sinopia-path-normal-is-the-file-that-emacs-opens
               "Two paths have the same normal form exactly when Emacs opens the same file.
And the normal form of a path is the same file as the path."
               (list (sinopia-gen-bind
                      (sinopia-test--gen-path)
                      (lambda (path)
                        ;; The other is often another spelling of the same, or it would never be.
                        (sinopia-gen-map
                         (pcase-lambda (`(,spell ,other)) (list path (funcall spell path other)))
                         (sinopia-gen-tuple
                          (list (sinopia-gen-element
                                 (list (lambda (_ other) other)
                                       (lambda (path _) (concat "./" path))
                                       (lambda (path _) (concat "b/../" path))
                                       (lambda (path _) (string-replace "/" "//" path))
                                       (lambda (path _) (string-replace "/" "/./" path))
                                       (lambda (path _) (concat path "/."))))
                                (sinopia-test--gen-path)))))))
               (pcase-lambda (`(,one ,other))
                 (let ((file (sinopia-test--file one))
                       (other-file (sinopia-test--file other)))
                   (or (not file)
                       (not other-file)
                       ;; The normal form is a spelling of the same file too.
                       (and (equal (sinopia-test--file (sinopia-path-normal one)) file)
                            (eq (equal (sinopia-path-normal one) (sinopia-path-normal other))
                                (equal file other-file)))))))
  "What `sinopia-path-normal' is: the name of a file, as Emacs takes it.")

(sinopia-law-ert sinopia-test--path-normal)

(ert-deftest sinopia-path-normal-meets-the-same-file-and-another ()
  "The law meets two spellings of one file, two files, and little of what it leaves out."
  (let ((tally (sinopia-law-tally
                sinopia-test--path-normal
                (pcase-lambda (`(,one ,other))
                  (let ((file (sinopia-test--file one))
                        (other-file (sinopia-test--file other)))
                    (list (cond ((not (and file other-file)) 'border)
                                ((equal one other) 'equal)
                                ((equal file other-file) 'same)
                                (t 'another))))))))
    (should (<= 20 (alist-get 'same tally 0)))
    (should (<= 20 (alist-get 'another tally 0)))
    (should (<= (alist-get 'border tally 0) 20))))

(ert-deftest sinopia-path-normal-examples ()
  (should (equal (seq-map #'sinopia-path-normal
                          '("a" "./a" "b/../a" "a//b" "a/." "a/" "/a/./b/../c" "../a" "a/.." "" "." "/" "./"))
                 '("a" "a" "a" "a/b" "a" "a/" "/a/c" "../a" "." "." "." "/" "./"))))

(defconst sinopia-test--flags '((a flag "all of them") (b value "where to"))
  "The options of the examples.")

(seq-do #'sinopia-law-ert
        (sinopia-codec-laws (sinopia-flags-codec 'sinopia-test-flags sinopia-test--flags)))

(defconst sinopia-test--flags-each '((at values "where") (b value "one"))
  "Options of which one may be given more than once.")

(defconst sinopia-test--flags-each-back
  (car (sinopia-codec-laws (sinopia-flags-codec 'sinopia-test-flags-each sinopia-test--flags-each)))
  "The law there and back, of options of which one may be given more than once.")

(sinopia-law-ert sinopia-test--flags-each-back)

(ert-deftest sinopia-flags-each-is-given-more-than-once ()
  "The law meets the option given more than once, which is what `values' is for."
  (should (<= 10 (alist-get t (sinopia-law-tally
                               sinopia-test--flags-each-back
                               (pcase-lambda (`(,options ,_))
                                 (list (< 1 (seq-count (lambda (option) (eq (car option) 'at))
                                                       options)))))
                            0))))

(ert-deftest sinopia-flags-examples ()
  (let ((parse (lambda (&rest argv) (sinopia-try (lambda () (sinopia-flags-parse sinopia-test--flags argv))))))
    (should (equal (funcall parse) '(ok (nil nil))))
    ;; In the order of the spec, wherever they were; the last of two stays.
    (should (equal (funcall parse "x" "--b" "1" "--a" "--b=2" "y")
                   '(ok (((a . t) (b . "2")) ("x" "y")))))
    ;; A value is taken as it is, and so is all that follows --.
    (should (equal (funcall parse "--b" "--a" "--" "--a" "--")
                   '(ok (((b . "--a")) ("--a" "--")))))
    (should (equal (funcall parse "--b=" "-a" "-") '(ok (((b . "")) ("-a" "-")))))
    ;; What cannot be read is a value too: which option, and what is wrong with it.
    (should (equal (seq-map (lambda (argv) (apply parse argv)) '(("--c=1") ("--a=1") ("--b")))
                   '((err (sinopia-flags-unknown "--c"))
                     (err (sinopia-flags-no-value "--a"))
                     (err (sinopia-flags-wants-value "--b")))))
    (should (equal (car (funcall parse "--" "--c")) 'ok))
    (should (equal (condition-case condition (sinopia-flags-parse sinopia-test--flags '("--c"))
                     (sinopia-flags-error (error-message-string condition)))
                   "Unknown option: \"--c\""))
    ;; One that may be given more than once keeps them all, in order; and is shown as it is read.
    (let ((spec '((at values "where") (b value "one"))))
      (should (equal (sinopia-flags-parse spec '("--at=x=1" "--b" "2" "--at" "y=2" "--b=3" "t"))
                     '(((at . "x=1") (at . "y=2") (b . "3")) ("t"))))
      (should (equal (sinopia-flags-show '(((at . "x=1") (at . "y=2")) nil)) '("--at=x=1" "--at=y=2")))
      (should (equal (car (sinopia-try (lambda () (sinopia-flags-parse spec '("--at"))))) 'err)))
    (should (equal (sinopia-flags-show '(((a . t) (b . "2")) ("x"))) '("--a" "--b=2" "--" "x")))
    (should (equal (sinopia-flags-usage sinopia-test--flags "  ")
                   "  --a  all of them\n  --b=VALUE  where to\n"))
    (should (equal (sinopia-codec-read (sinopia-flags-codec 'f sinopia-test--flags) "--b 'x y' z")
                   '(ok (((b . "x y")) ("z")))))))

(ert-deftest sinopia-codec-settles-reads-some-strings ()
  "The law that a string settles is not green only because the strings are refused."
  (should (equal (seq-remove
                  (lambda (codec)
                    (<= 10 (alist-get 'ok (sinopia-law-tally
                                           (nth 1 (sinopia-codec-laws codec))
                                           (lambda (string) (list (car (sinopia-codec-read codec string)))))
                                      0)))
                  sinopia-codecs)
                 nil)))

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

(defun sinopia-test--gen-broken-edit ()
  "A generator of (TEXT VALUE WHY): VALUE is an edit of TEXT, broken as WHY says.
WHY is `shape', `order' or `overlap'.  It is nil when there was nothing to
break, as the order of one replacement: then VALUE is an edit still."
  (sinopia-gen-bind
   ;; Long enough for more than one replacement, or there is no order to break.
   (sinopia-gen-map (lambda (text) (concat "abcdef" text)) (sinopia-gen-string))
   (lambda (text)
     (sinopia-gen-map
      (pcase-lambda (`(,edit ,break ,junk)) (cons text (funcall break edit junk)))
      (sinopia-gen-tuple
       (list (sinopia-gen-edit text)
             (sinopia-gen-element
              (list (lambda (edit _) (list (reverse edit) (and (cdr edit) 'order)))
                    (lambda (edit _)
                      (list (append (cdr edit) (seq-take edit 1)) (and (cdr edit) 'order)))
                    ;; The last one again: twice at the same place.
                    (lambda (edit _) (list (append edit (last edit)) (and edit 'overlap)))
                    ;; One more, that begins before the last one ends.
                    (lambda (edit _)
                      (pcase (car (last edit))
                        (`(,_ ,end ,_)
                         (list (append edit (list (list (1- end) (1+ end) "x"))) 'overlap))
                        (_ (list edit nil))))
                    (lambda (edit junk) (list (append edit (list junk)) 'shape))
                    (lambda (edit junk) (list (cons junk edit) 'shape))
                    (lambda (_ junk) (list junk 'shape))))
             ;; None is a replacement, and none a list of them.
             (sinopia-gen-element
              '(3 "a" a (1) (1 2) (2 1 "x") (1 2 x) (a 2 "x") (1 "2" "x") (1 2 "x" y)))))))))

(defconst sinopia-test--edit-out
  (sinopia-law 'sinopia-edit-out
               "What is not an edit is refused by its eliminators, and the buffer stays as it was."
               (list (sinopia-test--gen-broken-edit))
               (pcase-lambda (`(,text ,value ,why))
                 (let ((refusal (list 'wrong-type-argument 'sinopia-edit-p value)))
                   (if (not why)
                       (sinopia-edit-p value)
                     (and (not (sinopia-edit-p value))
                          (equal (condition-case condition
                                     (progn (sinopia-edit-denote value text) 'denoted)
                                   (wrong-type-argument condition))
                                 refusal)
                          (with-temp-buffer
                            (insert text)
                            (and (equal (condition-case condition
                                            (progn (sinopia-edit-apply value) 'applied)
                                          (wrong-type-argument condition))
                                        refusal)
                                 (equal (buffer-string) text))))))))
  "The check of the type of an edit, where one leaves it.
What is not one is known from how it was broken, not from `sinopia-edit-p'.")

(seq-do
 #'sinopia-law-ert
 (list
  (sinopia-law 'sinopia-edit-in
               "What is built as an edit is one: none, a replacement, a merge that went well."
               (list (sinopia-test--gen-parts 2))
               (pcase-lambda (`(,_ ,one ,other))
                 (and (sinopia-edit-p sinopia-edit-none)
                      (sinopia-edit-p one)
                      (sinopia-edit-p other)
                      (pcase (sinopia-edit-merge one other)
                        (`(ok ,edit) (sinopia-edit-p edit))))))
  sinopia-test--edit-out))

(ert-deftest sinopia-edit-out-meets-what-is-not-an-edit ()
  "The cases of the law out are broken in each way; and some are not."
  (let ((tally (sinopia-law-tally sinopia-test--edit-out
                                  (pcase-lambda (`(,_ ,_ ,why)) (list why)))))
    (should (equal (seq-remove (lambda (why) (<= 10 (alist-get why tally 0)))
                               '(shape order overlap nil))
                   nil))))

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

;;;; Effects: a plan, what it means, and the one place that does it

(seq-do #'sinopia-law-ert (sinopia-card-laws sinopia-effect))

;; The fields of an effect are of their types, and who leaves the sum asks.

(seq-do #'sinopia-law-ert
        (seq-mapcat #'sinopia-card-laws
                    (list sinopia-effect--text sinopia-effect--path sinopia-effect--then
                          sinopia-effect--command sinopia-effect--code)))

(defconst sinopia-test--fields
  '((out text) (say text) (write path text) (read path then) (ask command then)
    (run command then) (live command then) (prompt text then) (exit code))
  "Of what type each field of each effect is: said here by hand, for the tests.")

(defconst sinopia-test--not-of
  '((text 3 nil a ("x"))
    (path 3 nil a ("x"))
    (then 3 nil "f" (1 2))
    (command 3 "ls" (ls) ("ls" 3) (input "no secret" ("ls")) (told (maybe) ("ls")) (told (err) "ls"))
    (code "1" nil a 256 -1 1.5))
  "For each type of a field, values that are not of it.")

(defun sinopia-test--gen-spoiled ()
  "A generator of (FIELD EFFECT ...): the type of a field, and effects without it.
They are one effect, with each value that is not of that type in place of
the field."
  (sinopia-gen-map
   (pcase-lambda (`(,effect ,which))
     (let* ((fields (cdr (assq (car effect) sinopia-test--fields)))
            (index (% which (length fields)))
            (field (nth index fields)))
       (cons field
             (seq-map (lambda (value)
                        (seq-map-indexed (lambda (argument i) (if (= i (1+ index)) value argument))
                                         effect))
                      (cdr (assq field sinopia-test--not-of))))))
   (sinopia-gen-tuple (list (sinopia-card-gen sinopia-effect) (sinopia-gen-element '(0 1))))))

(defconst sinopia-test--fields-are-asked
  (sinopia-law 'sinopia-effect-with-a-field-not-of-its-type-is-refused
               "An effect with a field that is not of its type is refused by who leaves the sum.
By the fold, before anything of it is done, and by what cuts a plan."
               (list (sinopia-test--gen-spoiled))
               (pcase-lambda (`(,_ . ,effects))
                 (seq-every-p
                  (lambda (effect)
                    (let ((refused (list 'wrong-type-argument 'sinopia-effect effect))
                          (plan (list (sinopia-effect-out "before") effect)))
                      (seq-every-p (lambda (leave)
                                     (equal (condition-case condition (funcall leave)
                                              (wrong-type-argument condition))
                                            refused))
                                   (list (lambda () (sinopia-effect-kind effect))
                                         (lambda () (sinopia-effect-denote plan))
                                         (lambda () (sinopia-effect-dry plan))
                                         (lambda () (sinopia-effect-predict plan))))))
                  effects)))
  "The check of the type of the fields of an effect.")

(sinopia-law-ert sinopia-test--fields-are-asked)

(ert-deftest sinopia-effect-fields-are-spoiled-each-in-its-way ()
  "The law meets every constructor, and every type of field, with a field not of its type."
  (let ((tally (sinopia-law-tally sinopia-test--fields-are-asked
                                  (pcase-lambda (`(,field (,tag . ,_) . ,_)) (list tag field)))))
    ;; Nine constructors in a hundred cases: some come a few times, none never.
    (should (equal (seq-remove (lambda (class) (<= 3 (alist-get class tally 0)))
                               (append (seq-map #'car sinopia-test--fields)
                                       (seq-map #'car sinopia-test--not-of)))
                   nil))))

(ert-deftest sinopia-effect-fields-examples ()
  ;; What is generated as an effect is one that the fold takes: its fields are of their types.
  (should (equal (sinopia-law-check
                  (sinopia-law 'generated "" (list (sinopia-card-gen sinopia-effect))
                               (lambda (effect) (sinopia-effect-kind effect))))
                 nil))
  (should (equal (condition-case condition
                     (sinopia-effect-denote (list (sinopia-effect-write "a" 3)))
                   (wrong-type-argument condition))
                 '(wrong-type-argument sinopia-effect (write "a" 3))))
  ;; A code is one that a process can leave with: 256 would be 0 to who waits for it.
  (should-error (sinopia-effect-denote (list (sinopia-effect-exit 'boh))) :type 'wrong-type-argument)
  (should-error (sinopia-effect-denote (list (sinopia-effect-exit 256))) :type 'wrong-type-argument)
  (should (equal (nth 2 (sinopia-effect-denote (list (sinopia-effect-exit 255)))) 255))
  ;; A command is a list of texts, also fed with a secret and told.
  (should (equal (seq-map (lambda (command) (sinopia-effect-kind (sinopia-effect-ask command #'ignore)))
                          (list '("ls" "-l") nil
                                (sinopia-effect-input (sinopia-secret "s" "x") '("login"))
                                (sinopia-effect-told '(out) (sinopia-effect-told nil '("make")))))
                 '(reads reads reads reads)))
  ;; Nothing of the effect that is refused is done: not printed, not written, not run.
  (let ((world (lambda (&rest _) (error "done")))
        (emit (lambda (stream text) (throw 'printed (list stream text)))))
    (should (equal (seq-map (lambda (effect)
                              (condition-case condition
                                  (catch 'printed
                                    (sinopia-effect-fold (list effect) nil world world world world emit))
                                (error (car condition))))
                            (list (sinopia-effect-say 3) (sinopia-effect-write "a" 3)
                                  (sinopia-effect-read 3 #'ignore) (sinopia-effect-run "ls" #'ignore)
                                  (sinopia-effect-prompt 3 #'ignore)))
                   (make-list 5 'wrong-type-argument)))
    ;; What comes before it is done: the way out of a plan is an effect at a time.
    (should (equal (catch 'printed
                     (sinopia-effect-fold (list (sinopia-effect-out "before") (sinopia-effect-write "a" 3))
                                          nil world world world world emit))
                   '(out "before")))))

(defconst sinopia-test--world
  '(:commands ((("printf" "a") . (ok "a"))
               (("sh" "-c" "printf b; printf c >&2; exit 3") . (err (exit 3 "b" "c")))))
  "The world of the plans of `sinopia-test--gen-plan': what its commands answer.
It is what they answer when they are run, and nobody is there to be asked.")

(defun sinopia-test--gen-plan (&optional uses)
  "A generator of plans with every effect: they print, read, write, run and leave.
Their commands are those of `sinopia-test--world'.  USES are the functions that
make, of what a command that changes answered, the plan that follows it: one of
them is taken for each.  Without them, as after every other answer, the answer
is printed, and at times written in a file."
  (let* (;; Three files, each also by another spelling of its name.
         (path (sinopia-gen-element '("a" "./a" "b/../a" "b" ".//b" "c d")))
         ;; One reads also what is no file: a name that ends with a slash is a directory.
         (read (sinopia-gen-element '("a" "./a" "b/../a" "a/." "a/" "b" ".//b" "c d" "./c d")))
         (text (sinopia-gen-string))
         (argv (sinopia-gen-element (seq-map #'car (plist-get sinopia-test--world :commands))))
         ;; What was answered is printed, so that it shows.
         (show (lambda (answer) (list (sinopia-effect-out (format "%S" answer)))))
         ;; And it is kept in a file, at times: a change inside what follows an answer.
         (keep (lambda (answer)
                 (append (funcall show answer)
                         (list (sinopia-effect-write "b" (format "%S" answer))))))
         (after (sinopia-gen-element (list show keep)))
         ;; An effect that goes on: what it is of, and the plan that follows its answer.
         (going (lambda (effect what after)
                  (sinopia-gen-map (lambda (arguments) (apply effect arguments))
                                   (sinopia-gen-tuple (list what after)))))
         (used (if uses (sinopia-gen-element uses) after)))
    (sinopia-gen-list
     (sinopia-gen-one-of
      (list (sinopia-gen-map #'sinopia-effect-out text)
            (sinopia-gen-map #'sinopia-effect-say text)
            (sinopia-gen-map (lambda (arguments) (apply #'sinopia-effect-write arguments))
                             (sinopia-gen-tuple (list path text)))
            (funcall going #'sinopia-effect-read read after)
            (funcall going #'sinopia-effect-ask argv after)
            (funcall going #'sinopia-effect-run argv used)
            (funcall going #'sinopia-effect-live argv used)
            (funcall going #'sinopia-effect-prompt text after)
            ;; Not often, or little would be done after it.
            (sinopia-gen-map (lambda (code) (if code (sinopia-effect-exit code) (sinopia-effect-out "")))
                             (sinopia-gen-element '(nil nil nil 0 3))))))))

(defun sinopia-test--reached (plan)
  "The effects that PLAN comes to in `sinopia-test--world', in order.
Also those of the plans that its readings go on with, and none after an exit."
  (pcase-let ((`(,state ,read ,write ,run ,prompt) (sinopia-effect--meaning sinopia-test--world)))
    (named-let next ((plan plan) (state state) (reached nil))
      (let ((reached (cons (car plan) reached)))
        (pcase plan
          ('nil (reverse (cdr reached)))
          (`((exit ,_) . ,_) (reverse reached))
          (`((write ,path ,text) . ,rest) (next rest (funcall write state path text) reached))
          (`((read ,path ,k) . ,rest)
           (next (append (funcall k (funcall read state path)) rest) state reached))
          (`((prompt ,_ ,k) . ,rest)
           (next (append (funcall k (car (funcall prompt state))) rest) state reached))
          (`((,(or 'ask 'run 'live) ,argv ,k) . ,rest)
           (next (append (funcall k (funcall run state argv nil nil)) rest) state reached))
          (`(,_ . ,rest) (next rest state reached)))))))

(defconst sinopia-test--faithful
  (sinopia-law 'sinopia-effect-perform-is-faithful
               "Performing does to an empty directory what the meaning does to no files."
               (list (sinopia-test--gen-plan))
               (lambda (plan)
                 (equal (sinopia-test--perform-in-a-directory plan)
                        (sinopia-effect-denote plan sinopia-test--world))))
  "The law that ties the two eliminators; all the laws of the plans meet its cases.")

(ert-deftest sinopia-test-plans-come-to-every-effect ()
  "Each constructor of the effect is reached in some of the cases of the laws.
A new one that `sinopia-test--gen-plan' does not generate is seen here."
  (let ((tally (sinopia-law-tally sinopia-test--faithful
                                  (lambda (plan) (seq-map #'car (sinopia-test--reached plan))))))
    (should (equal (seq-remove (lambda (tag) (<= 10 (alist-get tag tally 0)))
                               (seq-map #'car (sinopia-card-intros sinopia-effect)))
                   nil))))

(defun sinopia-test--perform-in-a-directory (plan)
  "Do PLAN in a new directory: (OUT ERR CODE FILES), as `sinopia-effect-denote' gives.
Nobody answers, even if there is a person at the terminal the tests run in."
  (let ((default-directory (file-name-as-directory (make-temp-file "sinopia-test" t))))
    (unwind-protect
        (pcase-let ((`(,out ,err ,code . ,_)
                     (cl-letf (((symbol-function 'sinopia-effect--ask-person)
                                (lambda (state) (cons (sinopia-err 'no-person) state))))
                       (sinopia-effect-perform plan))))
          (list out err code
                (seq-map (lambda (file)
                           (cons file (with-temp-buffer
                                        (let ((coding-system-for-read 'utf-8-unix))
                                          (insert-file-contents file))
                                        (buffer-string))))
                         (directory-files default-directory nil "\\`[^.]"))))
      (delete-directory default-directory t))))

(sinopia-law-ert sinopia-test--faithful)

(defun sinopia-test--denote-later (plan &optional world)
  "What PLAN gives with the eliminator that does not wait, in the meaning of WORLD.
The world answers at once, so the answer is here when the call is over."
  (pcase-let* ((`(,state ,read ,write ,run ,prompt) (sinopia-effect--meaning world))
               (`(,out ,err ,code (,files . ,_))
                (catch 'sinopia-test-over
                  (sinopia-effect--loop
                   plan state read write
                   ;; By the function, and nil: as a world that answers later, but at once.
                   (lambda (state command emit told then)
                     (funcall then (funcall run state command emit told))
                     nil)
                   (lambda (state then) (funcall then (funcall prompt state)) nil)
                   #'ignore (lambda () t)
                   (lambda (result) (throw 'sinopia-test-over result))))))
    (list out err code files)))

(sinopia-law-ert
 (sinopia-law 'sinopia-effect-later-means-the-same
              "Not waiting means what waiting means."
              (list (sinopia-test--gen-plan))
              (lambda (plan)
                (equal (sinopia-test--denote-later plan sinopia-test--world)
                       (sinopia-effect-denote plan sinopia-test--world)))))

(defvar-local sinopia-test--over nil
  "What a plan done later gave, in a list, once it is over.")

(defun sinopia-test--later (plan &optional prompt)
  "Do PLAN with `sinopia-effect-perform-later', PROMPT its, and wait for the end."
  (with-temp-buffer
    (let ((box (current-buffer)))
      (sinopia-effect-perform-later
       plan (lambda (result) (with-current-buffer box (setq-local sinopia-test--over (list result))))
       nil prompt)
      (with-timeout (10 (error "The plan is not over"))
        (while (not sinopia-test--over) (accept-process-output nil 0.05)))
      (car sinopia-test--over))))

(sinopia-law-ert
 (sinopia-law 'sinopia-effect-perform-later-is-faithful
              "Performing later does to an empty directory what the meaning does to no files."
              (list (sinopia-test--gen-plan))
              (lambda (plan)
                (equal (cl-letf (((symbol-function 'sinopia-effect-perform)
                                  (lambda (plan &optional _emit) (sinopia-test--later plan))))
                         (sinopia-test--perform-in-a-directory plan))
                       (sinopia-effect-denote plan sinopia-test--world)))))

(ert-deftest sinopia-effect-perform-later-takes-a-long-plan ()
  "Done without waiting, a plan may be as long as one that waits.
Also where every answer comes at once: a command that cannot be started, a
question that nobody answers."
  (dolist (effect (list (sinopia-effect-out "x")
                        (sinopia-effect-ask '("/no/such/command") #'ignore)
                        (sinopia-effect-prompt "? " #'ignore)))
    (should (equal (nth 2 (sinopia-test--later (make-list 3000 effect))) 0))))

(ert-deftest sinopia-effect-later-examples ()
  "Commands and a person, with the eliminator that does not wait."
  (let* ((show (lambda (read) (list (sinopia-effect-out (format "%S" read)))))
         (plan (list (sinopia-effect-run '("printf" "%s|" "a b" "'$HOME") show)
                     (sinopia-effect-run '("sh" "-c" "echo so far; echo no >&2; exit 3") show)
                     (sinopia-effect-run '("sinopia-no-such-program") (lambda (_) nil))
                     (sinopia-effect-prompt "go? " show)))
         (expected '("(ok \"a b|'$HOME|\")(err (exit 3 \"so far\n\" \"no\n\"))(ok \"y\")"
                     "no\ngo? " 0 nil)))
    (should (equal (sinopia-test--later
                    plan (lambda (then) (run-at-time 0.05 nil then (sinopia-ok "y"))))
                   expected))
    ;; The meaning, with the same answers, says the same.
    (should (equal (sinopia-test--denote-later
                    plan '(:commands ((("printf" "%s|" "a b" "'$HOME") . (ok "a b|'$HOME|"))
                                      (("sh" "-c" "echo so far; echo no >&2; exit 3")
                                       . (err (exit 3 "so far\n" "no\n")))
                                      (("sinopia-no-such-program") . (err gone)))
                           :person ("y")))
                   expected))
    ;; With no one to ask, nobody answers.
    (should (equal (car (sinopia-test--later (list (sinopia-effect-prompt "go? " show))))
                   "(err no-person)"))))

(ert-deftest sinopia-effect-perform-later-does-not-wait-and-stops ()
  "Emacs is free while a command runs; killing the buffer of the plan stops it."
  (with-temp-buffer
    (let* ((box (current-buffer))
           (plan (list (sinopia-effect-run '("sleep" "30") (lambda (_) nil))
                       (sinopia-effect-out "never")))
           (work (sinopia-effect-perform-later
                  plan (lambda (result)
                         (with-current-buffer box (setq-local sinopia-test--over (list result)))))))
      (should (buffer-live-p work))
      (should-not sinopia-test--over)
      (kill-buffer work)
      (with-timeout (5 (error "The plan did not stop"))
        (while (not sinopia-test--over) (accept-process-output nil 0.05)))
      (should (equal (seq-take (car sinopia-test--over) 3) '("" "" 130))))))

(defun sinopia-test--change-p (effect)
  "Whether EFFECT changes the world."
  (and (memq (car effect) '(write run live)) t))

(defun sinopia-test--done (plan)
  "What PLAN comes to, each effect without the function it goes on with."
  (seq-map (lambda (effect) (seq-take effect 2)) (sinopia-test--reached plan)))

(defun sinopia-test--cut-p (cut plan which instead)
  "Whether CUT does what PLAN does up to its first effect that WHICH takes.
And then, in its place, what INSTEAD makes of that effect.  A PLAN that comes
to none is done whole."
  (let* ((reached (sinopia-test--reached plan))
         (first (seq-find which reached))
         (before (seq-take (sinopia-test--done plan)
                           (or (seq-position reached first #'eq) (length reached)))))
    (equal (sinopia-test--done cut)
           (append before (and first (sinopia-test--done (funcall instead first)))))))

(defun sinopia-test--says-instead (words code)
  "What says a change after WORDS and leaves with CODE: for `sinopia-test--cut-p'."
  (lambda (change)
    (list (sinopia-effect-say (concat words (sinopia-effect--words change) "\n"))
          (sinopia-effect-exit code))))

(seq-do
 #'sinopia-law-ert
 (list
  (sinopia-law 'sinopia-effect-instead-cuts-at-the-first
               "A plan cut at some effects does what it did up to the first of them.
Then what it was told to do instead; wherever that effect is, also in what
follows an answer."
               (list (sinopia-test--gen-plan)
                     (sinopia-gen-element '((write) (read) (ask prompt) (run live) (out) (exit)
                                            (read ask run live write))))
               (lambda (plan tags)
                 (let ((which (lambda (effect) (and (memq (car effect) tags) t)))
                       (instead (lambda (effect)
                                  (list (sinopia-effect-say (format "no %s\n" (car effect)))
                                        (sinopia-effect-exit 7)))))
                   (sinopia-test--cut-p (sinopia-effect-instead plan instead which)
                                        plan which instead))))
  (sinopia-law 'sinopia-effect-dry-says-the-first-change
               "A dry plan does what the plan does up to its first change, says it and stops."
               (list (sinopia-test--gen-plan))
               (lambda (plan)
                 (sinopia-test--cut-p (sinopia-effect-dry plan) plan #'sinopia-test--change-p
                                      (sinopia-test--says-instead "would " 0))))
  (sinopia-law 'sinopia-effect-reading-refuses-the-first-change
               "A plan held to reading does the same, and leaves with 1."
               (list (sinopia-test--gen-plan))
               (lambda (plan)
                 (sinopia-test--cut-p (sinopia-effect-reading plan) plan #'sinopia-test--change-p
                                      (sinopia-test--says-instead "refused, this only reads: " 1))))))

(ert-deftest sinopia-effect-kinds-are-those-of-the-sum ()
  "Every constructor has its kind, and the changes are those that these tests know."
  (let ((tags (seq-map #'car (sinopia-card-intros sinopia-effect))))
    (should (equal (seq-map #'car sinopia-effect-kinds) tags))
    (should (equal (seq-remove (lambda (row) (memq (nth 1 row) '(says reads changes leaves)))
                               sinopia-effect-kinds)
                   nil))
    ;; Said here by hand, and not asked of the table: it is what the table has to say.
    (should (equal (seq-filter (lambda (tag) (eq (nth 1 (assq tag sinopia-effect-kinds)) 'changes)) tags)
                   (seq-filter (lambda (tag) (sinopia-test--change-p (list tag))) tags)))
    (should (equal (sinopia-effect-kind (sinopia-effect-ask '("ls") #'ignore)) 'reads))
    (should (equal (sinopia-effect-kind (sinopia-effect-exit 0)) 'leaves))))

(ert-deftest sinopia-effect-what-is-not-an-effect-is-not-passed-on ()
  "A plan is not cut around what is not an effect: it is refused, as the fold refuses it."
  (dolist (junk '((boh) (delete "a") (out) (write "a") 3 "a"))
    (dolist (cut (list #'sinopia-effect-dry #'sinopia-effect-reading #'sinopia-effect-predict))
      (should (equal (condition-case condition
                         (funcall cut (list (sinopia-effect-out "x") junk))
                       (wrong-type-argument condition))
                     (list 'wrong-type-argument 'sinopia-effect junk))))
    (should (equal (condition-case condition (sinopia-effect-kind junk)
                     (wrong-type-argument condition))
                   (list 'wrong-type-argument 'sinopia-effect junk)))))

(sinopia-law-ert
 (sinopia-law 'sinopia-effect-run-each-stops-at-the-first-that-fails
              "All are run and the plan goes on, or the first that fails is told and no other is run."
              (list (sinopia-gen-list (sinopia-gen-element '(t nil))))
              (lambda (answers)
                (let* ((commands (seq-map-indexed (lambda (_ i) (list "c" (number-to-string i))) answers))
                       (asked (lambda (argv) (sinopia-effect-out (concat (cadr argv) " "))))
                       (world (list :commands
                                    (seq-mapn (lambda (argv ok)
                                                (cons argv (if ok '(ok "") '(err (exit 1 "" "")))))
                                              commands answers)))
                       (first (seq-position answers nil)))
                  (equal (sinopia-effect-denote
                          (sinopia-effect-run-each
                           commands
                           (lambda (argv reason) (list (sinopia-effect-out (format "%s %S" (cadr argv) reason))))
                           (list (sinopia-effect-out "then")))
                          world)
                         (list (if first (format "%d (exit 1 \"\" \"\")" first) "then") "" 0 nil))))))

(ert-deftest sinopia-effect-run-each-examples ()
  (let ((failed (lambda (argv _) (list (sinopia-effect-say (car argv)) (sinopia-effect-exit 1))))
        (then (list (sinopia-effect-out "done"))))
    ;; No command is no change: the plan is the one that follows.
    (should (equal (sinopia-effect-run-each nil failed then) then))
    ;; A command with no answer has failed, and the second is never run.
    (should (equal (sinopia-effect-denote (sinopia-effect-run-each '(("a") ("b")) failed then))
                   '("" "a" 1 nil)))
    ;; Dry, the first is said and none is run.
    (should (equal (sinopia-effect-denote
                    (sinopia-effect-dry (sinopia-effect-run-each '(("a") ("b")) failed then)))
                   '("" "would run a\n" 0 nil)))))

(ert-deftest sinopia-effect-dry-and-reading-examples ()
  (let* ((show (lambda (read) (list (sinopia-effect-out (format "%S" read)))))
         (plan (list (sinopia-effect-out "1")
                     (sinopia-effect-ask '("git" "status")
                                         (lambda (_) (list (sinopia-effect-out "2")
                                                           (sinopia-effect-run '("git" "push" "a b") show)
                                                           (sinopia-effect-out "never"))))
                     (sinopia-effect-write "a" "never")))
         (reads (list (sinopia-effect-read "a" show) (sinopia-effect-ask '("ls") show)
                      (sinopia-effect-exit 4) (sinopia-effect-write "a" "")))
         (world '(:files (("a" . "A")) :commands ((("ls") . (ok "a\n"))))))
    ;; What is asked is done; the first change, inside what follows a reading, is said.
    (should (equal (sinopia-effect-denote (sinopia-effect-dry plan))
                   '("12" "would run git push a\\ b\n" 0 nil)))
    (should (equal (sinopia-effect-denote (sinopia-effect-reading plan))
                   '("12" "refused, this only reads: run git push a\\ b\n" 1 nil)))
    (should (equal (sinopia-effect-denote (sinopia-effect-dry (list (sinopia-effect-write "a" ""))))
                   '("" "would write a\n" 0 nil)))
    ;; A plan that leaves before it changes anything means what it meant.
    (should (equal (sinopia-effect-denote (sinopia-effect-reading reads) world)
                   (sinopia-effect-denote reads world)))
    (should (equal (car (sinopia-effect-denote reads world)) "(ok \"A\")(ok \"a\n\")"))
    ;; Long plans are cut, and gone through, without going deep.
    (should (equal (length (sinopia-effect-dry (make-list 20000 (sinopia-effect-out "x")))) 20000))
    (should (equal (length (car (sinopia-effect-denote (make-list 20000 (sinopia-effect-out "x")))))
                   20000))))

(ert-deftest sinopia-effect-a-person-is-asked ()
  "The question is in the story; the answers come from the world, in order."
  (let* ((show (lambda (answer) (list (sinopia-effect-out (format "%S" answer)))))
         (plan (list (sinopia-effect-prompt "go? " show) (sinopia-effect-prompt "sure? " show))))
    (should (equal (sinopia-effect-denote plan '(:person ("y")))
                   '("(ok \"y\")(err no-person)" "go? sure? " 0 nil)))
    ;; It is a reading: a plan held to reading asks all the same.
    (should (equal (sinopia-effect-denote (sinopia-effect-reading plan) '(:person ("y" "n")))
                   '("(ok \"y\")(ok \"n\")" "go? sure? " 0 nil)))))

(ert-deftest sinopia-effect-perform-asks-as-it-runs ()
  (should (equal (sinopia-effect-perform
                  (list (sinopia-effect-ask '("printf" "a")
                                            (lambda (read) (list (sinopia-effect-out (format "%S" read)))))))
                 '("(ok \"a\")" "" 0 nil))))

(ert-deftest sinopia-effect-denote-examples ()
  (let ((show (lambda (read) (list (sinopia-effect-out (format "%S" read))))))
    (should (equal (sinopia-effect-denote nil) '("" "" 0 nil)))
    ;; What a reading goes on with comes before the rest, and exit leaves the rest undone.
    (should (equal (sinopia-effect-denote
                    (list (sinopia-effect-read "b" (lambda (_) (list (sinopia-effect-out "1"))))
                          (sinopia-effect-out "2")
                          (sinopia-effect-write "a" "new")
                          (sinopia-effect-exit 3)
                          (sinopia-effect-out "never"))
                    '(:files (("b" . "B") ("a" . "old"))))
                   '("12" "" 3 (("a" . "new") ("b" . "B")))))
    (should (equal (car (sinopia-effect-denote (list (sinopia-effect-read "a" show))))
                   "(err (file-missing \"a\"))"))
    ;; A file is one by whatever spelling of its path: in the world, read, and written.
    (should (equal (sinopia-effect-denote
                    (list (sinopia-effect-read "a" show)
                          (sinopia-effect-write "b/../a" "new")
                          (sinopia-effect-read ".//a" show)
                          ;; With a slash at its end it is a directory, and no file.
                          (sinopia-effect-read "a/" show))
                    '(:files (("./a" . "old"))))
                   '("(ok \"old\")(ok \"new\")(err (file-missing \"a/\"))" "" 0 (("a" . "new")))))
    (should (equal (car (sinopia-effect-denote
                         (list (sinopia-effect-run '("git" "ls-files") show)
                               (sinopia-effect-run '("git" "status") show))
                         '(:commands ((("git" "ls-files") . (ok "a\n"))))))
                   "(ok \"a\n\")(err (no-answer (\"git\" \"status\")))"))
    (should-error (sinopia-effect-denote '((sing "la"))))))

(ert-deftest sinopia-effect-perform-takes-a-command-that-ends-first ()
  "A command that is over before its input is closed gives what it printed all the same."
  (let ((close (symbol-function 'process-send-eof)))
    (cl-letf (((symbol-function 'process-send-eof)
               (lambda (process)
                 (while (process-live-p process) (accept-process-output process 0.01))
                 (funcall close process))))
      (should (equal (sinopia-effect-perform
                      (list (sinopia-effect-ask '("echo" "hi")
                                                (lambda (result) (list (sinopia-effect-out (format "%S" result)))))))
                     '("(ok \"hi\n\")" "" 0 nil))))))

(ert-deftest sinopia-effect-perform-runs-a-command-without-a-shell ()
  "The arguments are a list: a space, a quote and a dollar arrive as they are."
  (let* ((show (lambda (read) (list (sinopia-effect-out (format "%S" read)))))
         (plan (list (sinopia-effect-run '("printf" "%s|" "a b" "'$HOME") show)
                     (sinopia-effect-run '("sh" "-c" "echo so far; echo no >&2; exit 3") show))))
    ;; What a command printed before it left with a code is not lost; what it said on its
    ;; standard error is the story.
    (should (equal (sinopia-effect-perform plan)
                   '("(ok \"a b|'$HOME|\")(err (exit 3 \"so far\n\" \"no\n\"))" "no\n" 0 nil)))
    ;; The same plan, with the answers given: the meaning does not run anything.
    (should (equal (sinopia-effect-denote
                    plan '(:commands ((("printf" "%s|" "a b" "'$HOME") . (ok "a b|'$HOME|"))
                                      (("sh" "-c" "echo so far; echo no >&2; exit 3")
                                       . (err (exit 3 "so far\n" "no\n"))))))
                   '("(ok \"a b|'$HOME|\")(err (exit 3 \"so far\n\" \"no\n\"))" "no\n" 0 nil)))
    (should (equal (car (read (car (sinopia-effect-perform
                                     (list (sinopia-effect-run '("sinopia-no-such-program") show))))))
                   'err))))

(ert-deftest sinopia-effect-live-is-watched ()
  "A live command means: run it, and say what it printed: it is the story."
  (let* ((argv '("sh" "-c" "echo so far; echo no >&2; exit 3"))
         (show (lambda (read) (list (sinopia-effect-out (format "%S" read)))))
         (plan (list (sinopia-effect-out "1")
                     (sinopia-effect-live
                      argv (lambda (read) (list (sinopia-effect-say (symbol-name (car read))))))
                     (sinopia-effect-live '("printf" "2") #'ignore)))
         (meant '("1" "so far\nno\nerr2" 0 nil))
         (seen (generate-new-buffer " sinopia-test-seen")))
    (should (equal (sinopia-effect-denote
                    plan `(:commands ((,argv . (err (exit 3 "so far\n" "no\n")))
                                      (("printf" "2") . (ok "2")))))
                   meant))
    ;; Done, it is the same; and what was printed was given as it came, the command's too.
    (should (equal (sinopia-effect-perform
                    plan (lambda (_ text) (with-current-buffer seen (insert text))))
                   meant))
    (should (equal (seq-sort #'< (with-current-buffer seen (buffer-string)))
                   (seq-sort #'< (concat (car meant) (cadr meant)))))
    (kill-buffer seen)
    ;; It is a change: dry it is said, and held to reading it is refused.
    (should (equal (sinopia-effect-denote
                    (sinopia-effect-dry (list (sinopia-effect-live '("git" "push") show))))
                   '("" "would run git push\n" 0 nil)))
    (should (equal (nth 2 (sinopia-effect-denote (sinopia-effect-reading plan))) 1))
    ;; One that cannot be started printed nothing, and is an error as it is for `run'.
    (should (equal (car (read (car (sinopia-effect-perform
                                     (list (sinopia-effect-live '("sinopia-no-such-program") show))
                                     #'ignore))))
                   'err))))

;;;; A script, from the plan to the process

(defconst sinopia-test--conta (expand-file-name "test/giornata/conta.el" sinopia-test--root)
  "The script of the example.")

(ert-deftest sinopia-a-script-is-tested-without-a-disk ()
  "The plan of the example, on files that are an alist."
  ;; Loading the script would run it: `sinopia-script-load' does not.
  (sinopia-script-load sinopia-test--conta)
  (let ((files '(:files (("a" . "TODO one\nnothing\nTODO two\n") ("cut" . "TODO")))))
    (should (equal (sinopia-effect-denote (conta-plan (sinopia-script-input :argv '("a" "a"))) files)
                   (list "2 a\n2 a\n" "" 0 (plist-get files :files))))
    (should (equal (seq-take (sinopia-effect-denote
                              (conta-plan (sinopia-script-input :argv '("a" "cut" "a"))) files)
                             3)
                   '("2 a\n" "cut: the last line does not end\n" 1)))
    (should (equal (seq-take (sinopia-effect-denote (conta-plan (sinopia-script-input))) 3)
                   '("" "usage: conta FILE...\n" 2)))))

(defvar sinopia-test--stdin nil
  "The file that `sinopia-test--giornata' gives as the standard input, or nil for none.")

(defun sinopia-test--giornata (script &rest arguments)
  "Run SCRIPT with ARGUMENTS through bin/giornata: the list (CODE OUT ERR).
SCRIPT is a file, or the text of one to make.  Its standard input is the file
`sinopia-test--stdin'."
  (let* ((directory (file-name-as-directory (make-temp-file "sinopia-test" t)))
         (errors (expand-file-name "errors" directory))
         (file (if (file-exists-p script) script (expand-file-name "script.el" directory)))
         (process-environment
          (cons (concat "EMACS=" (expand-file-name invocation-name invocation-directory))
                (seq-remove (lambda (variable) (string-prefix-p "GIORNATA_DEBUG=" variable))
                            process-environment))))
    (unwind-protect
        (with-temp-buffer
          (unless (file-exists-p script) (write-region script nil file nil 'silent))
          (let ((code (apply #'call-process (expand-file-name "bin/giornata" sinopia-test--root)
                             sinopia-test--stdin (list t errors) nil file arguments)))
            (list code (buffer-string)
                  (with-temp-buffer (insert-file-contents errors) (buffer-string)))))
      (delete-directory directory t))))

(ert-deftest sinopia-giornata-gives-the-arguments-as-they-are ()
  "What Emacs would take for itself, and an argument with a space, reach the script."
  (should (equal (sinopia-test--giornata
                  (concat "#!/usr/bin/env giornata\n;;; -*- lexical-binding: t -*-\n"
                          "(sinopia-script-main (lambda (input) (list (sinopia-effect-out"
                          " (format \"%S\" (sinopia-script-input-argv input))))))\n")
                  "--version" "-h" "a b" "--" "")
                 '(0 "(\"--version\" \"-h\" \"a b\" \"--\" \"\")" ""))))

(ert-deftest sinopia-giornata-runs-the-example ()
  "The script counts itself: it says TODO three times."
  (should (equal (sinopia-test--giornata sinopia-test--conta sinopia-test--conta)
                 (list 0 (format "3 %s\n" sinopia-test--conta) "")))
  (should (equal (sinopia-test--giornata sinopia-test--conta "--version")
                 '(1 "" "--version: cannot be read\n"))))

(ert-deftest sinopia-giornata-is-lexical-and-leaves-with-the-code-of-the-plan ()
  "The cookie is on the second line, after the #! of the first."
  (should (equal (sinopia-test--giornata
                  (concat "#!/usr/bin/env giornata\n;;; -*- lexical-binding: t -*-\n"
                          "(sinopia-script-main (lambda (_) (list (sinopia-effect-out"
                          " (format \"%s è\" lexical-binding)) (sinopia-effect-exit 7))))\n"))
                 '(7 "t è" ""))))

(ert-deftest sinopia-giornata-refuses-a-script-that-is-not-lexical ()
  (pcase-let ((`(,code ,out ,err) (sinopia-test--giornata "(princ 1)\n")))
    (should (equal (list code out) '(2 "")))
    (should (string-match-p "no lexical-binding: t in the first two lines" err))))

(ert-deftest sinopia-giornata-keeps-what-was-printed-before-an-error ()
  "A write that cannot be done: what the plan had printed is there, and the code is 1."
  (pcase-let ((`(,code ,out ,err)
               (sinopia-test--giornata
                (concat ";;; -*- lexical-binding: t -*-\n"
                        "(sinopia-script-main (lambda (_) (list (sinopia-effect-out \"before\")"
                        " (sinopia-effect-say \"said\n\")"
                        " (sinopia-effect-write \"/sinopia-no-such-directory/a\" \"\")"
                        " (sinopia-effect-out \"after\"))))\n"))))
    (should (equal (list code out) '(1 "before")))
    (should (string-prefix-p "said\n" err))
    (should (equal (length (split-string err "\n" t)) 2))))

(ert-deftest sinopia-effect-a-command-tells-what-it-says-and-why-it-failed ()
  "A command tells, as they come, the streams it says; one that fails tells its error anyway."
  (let* ((noisy '("sh" "-c" "echo progress >&2; echo value"))
         (broken '("sh" "-c" "echo progress >&2; echo why >&2; exit 2"))
         (keep (lambda (read) (list (sinopia-effect-out (or (cadr read) "-")))))
         (plan (list (sinopia-effect-ask (sinopia-effect-told nil noisy) keep)
                     (sinopia-effect-ask (sinopia-effect-told '(out err) '("printf" "seen\n")) #'ignore)
                     (sinopia-effect-ask (sinopia-effect-told nil broken) #'ignore)))
         (meant '("value\n" "seen\nprogress\nwhy\n" 0 nil))
         (seen (generate-new-buffer " sinopia-test-seen")))
    (should (equal (sinopia-effect-denote
                    plan `(:commands ((,noisy . (ok "value\n"))
                                      (("printf" "seen\n") . (ok "seen\n"))
                                      (,broken . (err (exit 2 "" "progress\nwhy\n"))))))
                   meant))
    ;; Done: the progress of the quiet one is not seen; the failure is, all of it.
    (should (equal (sinopia-effect-perform
                    plan (lambda (channel text)
                           (when (eq channel 'tell) (with-current-buffer seen (insert text)))))
                   meant))
    (should (equal (with-current-buffer seen (buffer-string)) "seen\nprogress\nwhy\n"))
    (kill-buffer seen)
    ;; Told is said, not run: a dry run shows the command, and a world answers it by its words.
    (should (equal (sinopia-effect--show (sinopia-effect-told nil '("ls" "-1"))) "ls -1"))
    (should-error (sinopia-effect-told '(stdout) '("ls")))))

(ert-deftest sinopia-effect-perform-gives-what-is-printed-as-it-comes ()
  (let* ((seen (list nil))
         (result (sinopia-effect-perform
                  (list (sinopia-effect-out "a") (sinopia-effect-say "b") (sinopia-effect-out "c"))
                  (lambda (channel text) (setcar seen (cons (list channel text) (car seen)))))))
    (should (equal result '("ac" "b" 0 nil)))
    (should (equal (reverse (car seen)) '((out "a") (say "b") (out "c"))))))

(ert-deftest sinopia-giornata-sends-the-story-where-it-is-told ()
  "What commands tell goes where who starts the script says; what the plan says stays."
  (let* ((directory (make-temp-file "sinopia-test-story" t))
         (story (expand-file-name "calls/one.log" directory))
         (script (lambda (where)
                   (format (concat "#!/usr/bin/env giornata\n;;; -*- lexical-binding: t -*-\n"
                                   "(sinopia-script-main (lambda (_) (list (sinopia-effect-say \"tree\\n\")"
                                   " (sinopia-effect-ask '(\"sh\" \"-c\" \"echo noise >&2; echo v\")"
                                   " (lambda (asked) (list (sinopia-effect-out (cadr asked)))))))"
                                   " (lambda (_) %S))\n")
                           where))))
    (unwind-protect
        (progn
          ;; Nowhere said: on the standard error, as a shell.
          (should (equal (sinopia-test--giornata (funcall script nil)) '(0 "v\n" "tree\nnoise\n")))
          ;; A file: the story is there, and its path is said last.
          (should (equal (sinopia-test--giornata (funcall script story))
                         (list 0 "v\n" (format "tree\nstory: %s\n" (abbreviate-file-name story)))))
          (should (equal (with-temp-buffer (insert-file-contents story) (buffer-string)) "noise\n")))
      (delete-directory directory t))))

(ert-deftest sinopia-giornata-reads-its-standard-input-when-it-asks ()
  "The standard input is a file with a path: given, it is read to its end; none, it is empty."
  (let ((script (concat "#!/usr/bin/env giornata\n;;; -*- lexical-binding: t -*-\n"
                        "(sinopia-script-main (lambda (_) (list (sinopia-effect-read"
                        " sinopia-effect-stdin (lambda (read) (list (sinopia-effect-out"
                        " (cadr read))))))))\n"))
        (given (make-temp-file "sinopia-test-stdin" nil nil "(a . \"b\")\nè qui\n")))
    (unwind-protect
        (progn
          (should (equal (let ((sinopia-test--stdin given)) (sinopia-test--giornata script))
                         '(0 "(a . \"b\")\nè qui\n" "")))
          (should (equal (sinopia-test--giornata script) '(0 "" ""))))
      (delete-file given)))
  (should (equal (seq-take (sinopia-effect-denote
                            (list (sinopia-effect-read
                                   sinopia-effect-stdin
                                   (lambda (read) (list (sinopia-effect-out (cadr read))))))
                            (list :files (list (cons sinopia-effect-stdin "x\n"))))
                            3)
                 '("x\n" "" 0))))

(ert-deftest sinopia-giornata-gives-the-environment-and-runs-dry ()
  "The script reads its own option, and makes its plan dry: one line of its own."
  (let ((process-environment (cons "SINOPIA_TEST=è qui" process-environment))
        (script (concat ";;; -*- lexical-binding: t -*-\n"
                        "(sinopia-script-main (lambda (input)"
                        " (funcall (if (assq 'dry-run (car (sinopia-flags-parse '((dry-run flag \"\"))"
                        " (sinopia-script-input-argv input)))) #'sinopia-effect-dry #'identity)"
                        " (list (sinopia-effect-out (cdr (assoc \"SINOPIA_TEST\""
                        " (sinopia-script-input-env input)))) (sinopia-effect-run (list \"false\") #'ignore)"
                        " (sinopia-effect-exit 5)))))\n")))
    (should (equal (sinopia-test--giornata script) '(5 "è qui" "")))
    (should (equal (sinopia-test--giornata script "--dry-run") '(0 "è qui" "would run false\n")))))

(ert-deftest sinopia-giornata-makes-one-line-of-an-error ()
  (should (equal (sinopia-test--giornata ";;; -*- lexical-binding: t -*-\n(error \"boom\")\n")
                 '(1 "" "boom\n"))))

;;;; A plan read as its prediction

(sinopia-law-ert
 (sinopia-law 'sinopia-effect-predict-changes-nothing
              "A plan read as its prediction writes nothing and runs nothing."
              (list (sinopia-test--gen-plan))
              (lambda (plan)
                (not (seq-some #'sinopia-test--change-p
                               (sinopia-test--reached (sinopia-effect-predict plan)))))))

(defconst sinopia-test--uses
  (let ((of (lambda (make)
              (lambda (result)
                (pcase-exhaustive result
                  (`(ok ,printed) (funcall make printed))
                  (`(err ,_) (list (sinopia-effect-say "failed\n") (sinopia-effect-exit 2))))))))
    (list
     ;; Only whether it went well: this much a prediction knows.
     (lambda (result) (list (sinopia-effect-out (symbol-name (car result)))))
     ;; What it printed, as it is, shown, made into another text, and measured.
     (funcall of (lambda (printed) (list (sinopia-effect-out printed))))
     (funcall of (lambda (printed) (list (sinopia-effect-out (format "%S" printed)))))
     (funcall of (lambda (printed) (list (sinopia-effect-out (upcase printed)))))
     (funcall of (lambda (printed) (list (sinopia-effect-out (number-to-string (length printed))))))
     ;; Kept in a file, which is then read and printed.
     (funcall of (lambda (printed)
                   (list (sinopia-effect-write "kept" printed)
                         (sinopia-effect-read
                          "kept" (lambda (read) (list (sinopia-effect-out (format "%S" read))))))))
     ;; Used after a reading, and as an argument of a command.
     (funcall of (lambda (printed)
                   (list (sinopia-effect-read
                          "b" (lambda (_) (list (sinopia-effect-out (concat printed "!"))))))))
     (funcall of (lambda (printed) (list (sinopia-effect-run (list "printf" printed) #'ignore))))))
  "What a plan may do of what a command that changes answered, and is foreseen or said.
Not here, because a prediction does not see it: a question about what it
printed, as with `equal'.  See `sinopia-effect-predict-does-not-see-a-question'.")

(defconst sinopia-test--unpredictable "not predictable: it uses what a change printed\n"
  "What a prediction says last, when the plan uses what a change printed.")

(defconst sinopia-test--foresees
  (let ((world (list :commands (seq-map (lambda (command) (cons (car command) (sinopia-ok "done\n")))
                                        (plist-get sinopia-test--world :commands))
                     :person '("yes"))))
    (sinopia-law 'sinopia-effect-predict-says-what-would-be-printed
                 "Where the commands succeed, a prediction prints what the plan prints.
Or it says that the plan is not predictable, and what it printed before is what
the plan prints first.  What it puts in place of what a change printed is never
shown."
                 (list (sinopia-test--gen-plan sinopia-test--uses))
                 (lambda (plan)
                   (pcase-let ((`(,out ,_ ,code ,_) (sinopia-effect-denote plan world))
                               (`(,foreseen ,story ,foreseen-code ,_)
                                (sinopia-effect-denote (sinopia-effect-predict plan) world)))
                     ;; What stands for what a change printed is never shown.
                     (and (not (string-search (format "%s" sinopia-effect--predicted)
                                              (concat foreseen story)))
                          (if (string-suffix-p sinopia-test--unpredictable story)
                              (and (equal foreseen-code 1) (string-prefix-p foreseen out))
                            (and (equal foreseen out) (equal foreseen-code code))))))))
  "What a prediction is for.")

(sinopia-law-ert sinopia-test--foresees)

(ert-deftest sinopia-effect-predict-meets-what-it-can-and-cannot-foresee ()
  "The law meets plans with changes that are foreseen, and plans that cannot be."
  (let* ((world (list :commands (seq-map (lambda (command) (cons (car command) (sinopia-ok "done\n")))
                                         (plist-get sinopia-test--world :commands))))
         (tally (sinopia-law-tally
                 sinopia-test--foresees
                 (lambda (plan)
                   (list (cond ((string-suffix-p
                                 sinopia-test--unpredictable
                                 (nth 1 (sinopia-effect-denote (sinopia-effect-predict plan) world)))
                                'cannot)
                               ((seq-some #'sinopia-test--change-p (sinopia-test--reached plan))
                                'foreseen)))))))
    (should (equal (seq-remove (lambda (class) (<= 10 (alist-get class tally 0))) '(cannot foreseen))
                   nil))))

(ert-deftest sinopia-effect-predict-does-not-see-a-question ()
  "An example of what the law leaves out: this is what happens, not what should.
A plan that asks whether what a change printed is some text is answered no,
whatever the command would print: the prediction is wrong, and does not say so."
  (let ((world '(:commands ((("make") . (ok "made\n")))))
        (plan (list (sinopia-effect-run
                     '("make") (pcase-lambda (`(ok ,printed))
                                 (list (sinopia-effect-out (if (equal printed "made\n") "yes" "no"))))))))
    (should (equal (seq-take (sinopia-effect-denote plan world) 3) '("yes" "" 0)))
    (should (equal (seq-take (sinopia-effect-denote (sinopia-effect-predict plan) world) 3)
                   '("no" "would run make\n" 0)))))

(ert-deftest sinopia-effect-predict-examples ()
  (let* ((name (lambda (version) (concat "shop:" version)))
         ;; It reads the version, builds, and prints the name it built: predictable.
         (build (list (sinopia-effect-ask
                       '("version")
                       (pcase-lambda (`(ok ,version))
                         (list (sinopia-effect-live
                                (list "docker" "build" (funcall name version))
                                (lambda (_) (list (sinopia-effect-out (funcall name version))))))))))
         ;; It prints what the command printed: not predictable.
         (echo (list (sinopia-effect-run '("push") (pcase-lambda (`(ok ,out)) (list (sinopia-effect-out out))))))
         (world '(:commands ((("version") . (ok "1.0"))
                             (("docker" "build" "shop:1.0") . (ok "step 1\n"))))))
    ;; What it gives is what it would give, after what it would do; nothing is built.
    (should (equal (sinopia-effect-denote (sinopia-effect-predict build) world)
                   '("shop:1.0" "would run docker build shop:1.0\n" 0 nil)))
    (should (equal (car (sinopia-effect-denote build world)) "shop:1.0"))
    (should (equal (sinopia-effect-denote (sinopia-effect-predict echo))
                   (list "" (concat "would run push\n" sinopia-test--unpredictable) 1 nil)))
    ;; Keeping what a change printed in a file is not using it: nothing of it is shown.
    (should (equal (sinopia-effect-denote
                    (sinopia-effect-predict
                     (list (sinopia-effect-run
                            '("push") (pcase-lambda (`(ok ,out))
                                        (list (sinopia-effect-write "log" out) (sinopia-effect-out "kept")))))))
                   '("kept" "would run push\nwould write log\n" 0 nil)))
    ;; An error of the plan that is not about what a change printed is an error still.
    (should (equal (condition-case condition
                       (sinopia-effect-predict
                        (list (sinopia-effect-run '("push") (lambda (_) (car 3)))))
                     (wrong-type-argument condition))
                   '(wrong-type-argument listp 3)))
    ;; A write is said and not made, and what follows it goes on.
    (should (equal (sinopia-effect-denote
                    (sinopia-effect-predict (list (sinopia-effect-write "a" "x") (sinopia-effect-out "on"))))
                   '("on" "would write a\n" 0 nil)))))

(ert-deftest sinopia-effect-predict-reads-what-it-wrote ()
  "What a plan prints of a file it wrote is the same, predicted and done."
  (let ((show (lambda (path) (sinopia-effect-read
                              path (pcase-lambda (`(ok ,text)) (list (sinopia-effect-out text))))))
        (world '(:files (("a" . "old") ("b" . "b")))))
    (dolist (plan (list (list (sinopia-effect-write "a" "new") (funcall show "a"))
                        (list (sinopia-effect-write "a" "new") (sinopia-effect-write "a" "newer")
                              (funcall show "b") (funcall show "a"))
                        ;; Written in the answer of a reading, read after it.
                        (list (sinopia-effect-read "a" (lambda (_) (list (sinopia-effect-write "a" "new"))))
                              (funcall show "a"))))
      (should (equal (car (sinopia-effect-denote (sinopia-effect-predict plan) world))
                     (car (sinopia-effect-denote plan world)))))))

(ert-deftest sinopia-a-story-is-read-only-by-its-owner ()
  (let ((file (make-temp-name (expand-file-name "sinopia-story" temporary-file-directory))))
    (unwind-protect
        (progn (funcall (sinopia-script--emit file) 'tell "told\n")
               (should (equal (file-modes file) #o600)))
      (delete-file file))))

;;;; Secrets

(ert-deftest sinopia-secret-is-printed-as-its-name ()
  (let* ((secret (sinopia-secret "registry" "TOKEN"))
         (login (sinopia-effect-input secret '("docker" "login" "--password-stdin")))
         (plan (list (sinopia-effect-run login (lambda (_) (list (sinopia-effect-out "in")))))))
    (should (equal (sinopia-secret-text secret) "TOKEN"))
    ;; Printed, however it is printed, it is its name.
    (should (equal (format "%S" secret) "(secret registry)"))
    (should (equal (format "%s" (list login)) "((input (secret registry) (docker login --password-stdin)))"))
    (should-not (string-search "TOKEN" (prin1-to-string plan)))
    ;; Dry, the command is said with what it is fed with, by name.
    (should (equal (sinopia-effect-denote (sinopia-effect-dry plan))
                   '("" "would run docker login --password-stdin < (secret registry)\n" 0 nil)))
    ;; Its meaning is that of the command fed with it.
    (should (equal (car (sinopia-effect-denote
                         plan (list :commands
                                    '(((input "TOKEN" ("docker" "login" "--password-stdin")) . (ok ""))))))
                   "in"))
    ;; Fed with another text, it is another command, which has no answer.
    (should (equal (car (sinopia-effect-denote
                         (list (sinopia-effect-ask login (lambda (result) (list (sinopia-effect-out (symbol-name (car result)))))))
                         (list :commands
                                    '(((input "OTHER" ("docker" "login" "--password-stdin")) . (ok ""))))))
                   "err"))
    ;; Read back, it is a name and no more.
    (should-not (sinopia-secret-p (car (read-from-string (format "%S" secret)))))
    (should-error (sinopia-effect-input "TOKEN" '("docker" "login")))))

(ert-deftest sinopia-secret-goes-to-the-command-by-its-input ()
  (let ((secret (sinopia-secret "s" "TOKEN")))
    (should (equal (sinopia-effect-perform
                    (list (sinopia-effect-ask (sinopia-effect-input secret '("cat"))
                                              (lambda (read) (list (sinopia-effect-out (format "%S" read)))))))
                   '("(ok \"TOKEN\")" "" 0 nil)))
    ;; Live, it is fed as well, and what the command prints is said.
    (should (equal (sinopia-effect-perform
                    (list (sinopia-effect-live (sinopia-effect-input secret '("wc" "-c")) #'ignore)))
                   '("" "5\n" 0 nil)))))

;;;; Steps

(defun sinopia-test--said (steps)
  "What STEPS mean, followed by printing their value: (OUT ERR CODE FILES)."
  (sinopia-effect-denote (funcall steps (lambda (value) (list (sinopia-effect-out (format "=%S" value)))))))

(defun sinopia-test--saying (text)
  "The function that makes of a value the steps that print TEXT and give the value with TEXT."
  (lambda (value)
    (sinopia-steps-use (sinopia-steps-of (list (sinopia-effect-out text)))
                       (lambda (_) (sinopia-steps-done (format "%s%s" value text))))))

(seq-do
 #'sinopia-law-ert
 (list
  (sinopia-law 'sinopia-steps-left-identity
               "Done, then use, is the function applied to the value."
               (list (sinopia-gen-string) (sinopia-gen-string))
               (lambda (value text)
                 (let ((f (sinopia-test--saying text)))
                   (equal (sinopia-test--said (sinopia-steps-use (sinopia-steps-done value) f))
                          (sinopia-test--said (funcall f value))))))
  (sinopia-law 'sinopia-steps-right-identity
               "Use, then done, is the steps themselves."
               (list (sinopia-gen-string) (sinopia-gen-string))
               (lambda (value text)
                 (let ((m (funcall (sinopia-test--saying text) value)))
                   (equal (sinopia-test--said (sinopia-steps-use m #'sinopia-steps-done))
                          (sinopia-test--said m)))))
  (sinopia-law 'sinopia-steps-associativity
               "Two uses nest either way."
               (list (sinopia-gen-string) (sinopia-gen-string) (sinopia-gen-string))
               (lambda (a b c)
                 (let ((m (funcall (sinopia-test--saying a) ""))
                       (f (sinopia-test--saying b))
                       (g (sinopia-test--saying c)))
                   (equal (sinopia-test--said (sinopia-steps-use (sinopia-steps-use m f) g))
                          (sinopia-test--said
                           (sinopia-steps-use m (lambda (x) (sinopia-steps-use (funcall f x) g))))))))))

(ert-deftest sinopia-steps-examples ()
  (let* ((read (sinopia-steps
                 (use text (sinopia-steps-effect #'sinopia-effect-read "notes"))
                 (use _    (sinopia-steps-of (list (sinopia-effect-out "read "))))
                 (pcase text
                   (`(ok ,words) (done (length words)))
                   (_ (fail "no notes" 2)))))
         (count 0)
         (lazy (sinopia-steps
                 (use _ (progn (setq count (1+ count)) (sinopia-steps-done nil)))
                 (done count))))
    (should (equal (sinopia-test--said read) '("read " "no notes\n" 2 nil)))
    (should (equal (sinopia-effect-denote
                    (funcall read (lambda (n) (list (sinopia-effect-out (format "%d" n)))))
                    '(:files (("notes" . "four"))))
                   '("read 4" "" 0 (("notes" . "four")))))
    ;; No line is built before the plan is asked for.
    (should (equal count 0))
    (should (equal (sinopia-steps-plan lazy) nil))
    (should (equal count 1))
    ;; A line that is not a use, before the last, is refused where it is written.
    (should-error (macroexpand-all '(sinopia-steps (done 1) (done 2))))))

;;;; The good parts

(ert-deftest sinopia-keeps-to-the-good-parts ()
  "Sinopia is written in the subset of Emacs Lisp of tools/good-parts.el."
  (should (equal (sinopia-good-parts-check sinopia-test--root) nil)))

(ert-deftest sinopia-good-parts-see-the-bad-parts ()
  "An assignment to a local name and a destructive function are seen, wherever they are."
  (should (equal (sinopia-good-parts-check-form
                  '(defun f (xs) (let ((acc nil)) (dolist (x xs) (push x acc)) (nreverse acc))))
                 '("push assigns the local name `acc' again" "nreverse: destructive: use `reverse'")))
  (should (equal (sinopia-good-parts-check-form '(setq fill-column 80)) nil))
  ;; A name bound inside does not hide one assigned outside it, and quoted data is data.
  (should (equal (sinopia-good-parts-check-form
                  '(defun f (n) (let ((m 1)) (setq n m)) '(nconc)))
                 '("setq assigns the local name `n' again")))
  (should (equal (sinopia-good-parts-check-form '(mapcar #'nreverse lists))
                 '("#'nreverse: destructive: use `reverse'"))))

(ert-deftest sinopia-good-parts-see-a-macro ()
  "Every way of defining a macro is refused, but for the macros that are said to be there.
A macro of Emacs is used, and to write its name in a list is not to define one."
  (should (equal (seq-remove (lambda (form) (sinopia-good-parts-check-form form))
                             '((defmacro m (&rest body) body)
                               (cl-defmacro m (&key a) a)
                               (progn (defmacro m () nil))
                               (cl-macrolet ((m () nil)) (m))
                               (macrolet ((m () nil)) (m))
                               (pcase-defmacro m (a) a)))
                 nil))
  (should (equal (seq-filter #'sinopia-good-parts-check-form
                             '((defmacro sinopia-defdata (name) name)
                               (named-let next ((k 0)) (when (< k 3) (next (1+ k))))
                               (memq head '(defmacro cl-defmacro))))
                 nil)))

(ert-deftest sinopia-good-parts-are-those-of-the-skill ()
  "What the check refuses is said in the skill `good-parts', which other repositories take."
  (let ((skill (with-temp-buffer
                 (insert-file-contents
                  (expand-file-name ".agents/skills/good-parts/SKILL.md" sinopia-test--root))
                 (buffer-string))))
    (should (equal (seq-remove (lambda (name) (string-search (format "`%s`" name) skill))
                               (append (seq-map #'car sinopia-good-parts-forbidden)
                                       sinopia-good-parts--assigners
                                       sinopia-good-parts-macros))
                   nil))))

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
