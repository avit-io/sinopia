;;; sinopia-codec.el --- In place of strings that mean something  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; "C-x C-f", "/usr/share/doc", "ls -l 'a b'": strings that mean something are values that have
;; lost their eliminators.  To take one apart one parses it again, every time, by hand.
;;
;; A codec is the pair that gives them back: `sinopia-codec-read', from the string to the value,
;; and `sinopia-codec-show', from the value to the string.  One works on the value and makes the
;; string at the edge, where Emacs wants it.  Reading can fail, so it gives a result.
;;
;; Nothing is parsed here that Emacs does not parse already: a codec gives a name to a pair
;; that Emacs has, and a law that says in which sense the pair is one.  Where the functions of
;; Emacs are not inverse of each other, the law finds it, and the codec says where the border
;; is.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)

(cl-defstruct (sinopia-codec (:constructor sinopia-codec) (:copier nil))
  "A way of reading a value from a string and of showing it as one.
PARSE takes the string and gives the value, or signals an error; RENDER takes the
value and gives the string; GEN generates the values."
  (name nil :read-only t)
  (parse nil :read-only t)
  (render nil :read-only t)
  (gen nil :read-only t))

(defun sinopia-codec-read (codec string)
  "Read STRING as CODEC does: (ok VALUE), or (err CONDITION) if it is not one."
  (sinopia-try (lambda () (funcall (sinopia-codec-parse codec) string))))

(defun sinopia-codec-show (codec value)
  "The string that CODEC shows VALUE as."
  (funcall (sinopia-codec-render codec) value))

(defun sinopia-codec-laws (codec)
  "The laws of CODEC, a list.
There and back: reading what was shown gives the value.  Settling: a string that
is read, once shown, is read as the same value; showing normalizes, and once is
enough."
  (let ((name (sinopia-codec-name codec))
        (back (lambda (value)
                (equal (sinopia-codec-read codec (sinopia-codec-show codec value))
                       (sinopia-ok value)))))
    (list (sinopia-law (intern (format "%s-there-and-back" name))
                       "Reading what was shown gives the value back."
                       (list (sinopia-codec-gen codec))
                       back)
          (sinopia-law (intern (format "%s-settles" name))
                       "Any string is refused, or read as a value that shows and reads back."
                       (list (sinopia-gen-string "abC-<> /'\\\n"))
                       (lambda (string)
                         (pcase (sinopia-codec-read codec string)
                           (`(ok ,value) (funcall back value))
                           (`(err ,_) t)))))))

;;;; Keys: "C-x C-f" and the vector of events

(defconst sinopia-key
  (sinopia-codec
   :name 'sinopia-key
   ;; `key-parse' reads also what `key-valid-p' refuses, and gives something else: ask first.
   :parse (lambda (string)
            (if (key-valid-p string)
                (key-parse string)
              (signal 'wrong-type-argument (list 'key-valid-p string))))
   :render #'key-description
   ;; No empty sequence: `key-valid-p' refuses "", which is how [] is shown.
   :gen (sinopia-gen-map
         (lambda (keys) (key-parse (string-join (or keys '("a")) " ")))
         (sinopia-gen-list (sinopia-gen-element
                            '("a" "C-x" "C-f" "M-x" "C-M-a" "<f5>" "C-<return>" "SPC" "RET" "TAB")))))
  "A sequence of keys: the string of `key-valid-p' and the vector of events.")

;;;; Paths: "/usr/share/doc" and the list of its names

(defun sinopia-path--parse (string)
  "The names of the path STRING, or an error if they would not give STRING back."
  (let ((names (file-name-split string)))
    ;; `file-name-split' forgets a doubled slash and the empty path, and reads "/" as three.
    (if (and names (equal (string-join names "/") string) (not (equal string "/")))
        names
      (signal 'wrong-type-argument (list 'sinopia-path string)))))

(defconst sinopia-path
  (sinopia-codec
   :name 'sinopia-path
   :parse #'sinopia-path--parse
   :render (lambda (names) (string-join names "/"))
   :gen (sinopia-gen-map
         (pcase-lambda (`(,absolute ,names ,directory))
           (append (and absolute '("")) names (and directory '(""))))
         (sinopia-gen-tuple
          (list (sinopia-gen-element '(nil t))
                (sinopia-gen-map (lambda (names) (cons "usr" names))
                                 (sinopia-gen-list (sinopia-gen-element '("a" "b.txt" "c d" ".."))))
                (sinopia-gen-element '(nil t))))))
  "A path: the string, and the list of its names.
An empty name at the beginning says the path is absolute, one at the end that
it names a directory.  The root alone, the empty path and a doubled slash are
not read.")

(defun sinopia-path-normal (path)
  "PATH as the name of a file, the way Emacs takes it when it opens one.
Without what says nothing: no `.', no empty name between two slashes, and no
`..' after a name, which takes the name away.  So two paths are the same file,
from whatever directory, exactly when their normal forms are equal: a, ./a and
b/../a are a.  A slash at the end stays: a/ is a directory, and no file.
Nothing is looked up: the text of the path says it, as for `expand-file-name',
of which this is the part that does not ask where one is.  So a and /here/a
stay two, `~' is not the home of anyone, and a link is a name like the others.
Not so where Emacs has borders of its own: a path that begins with two slashes
is taken as one that begins with one."
  (let* ((absolute (string-prefix-p "/" path))
         (directory (string-suffix-p "/" path))
         (names (seq-reduce (lambda (names name)
                              (cond ((member name '("" ".")) names)
                                    ((and (equal name "..") names (not (equal (car names) "..")))
                                     (cdr names))
                                    (t (cons name names))))
                            (split-string path "/")
                            nil))
         (body (string-join (reverse names) "/")))
    (cond ((and absolute (null names)) "/")
          ((null names) (if directory "./" "."))
          (t (concat (if absolute "/" "") body (if directory "/" ""))))))

;;;; Command lines: "ls -l 'a b'" and the list of arguments

(defconst sinopia-argv
  (sinopia-codec
   :name 'sinopia-argv
   :parse #'split-string-shell-command
   ;; Not `combine-and-quote-strings': it loses the empty argument, and its quotes are not
   ;; those that `split-string-shell-command' reads.  An argument the shell reads as it is
   ;; stays as it is: shop:1.0, not shop\:1.0.
   :render (lambda (arguments)
             (mapconcat (lambda (argument)
                          (if (string-match-p "\\`[-A-Za-z0-9_./:=@,+%]+\\'" argument)
                              argument
                            (shell-quote-argument argument)))
                        arguments " "))
   :gen (sinopia-gen-list (sinopia-gen-string "ab '\"\\\n$è:=/")))
  "A command line: the string for the shell, and the list of its arguments.")

;;;; Lines: "a\nb\n" and the list of its lines

(defconst sinopia-lines
  (sinopia-codec
   :name 'sinopia-lines
   ;; `split-string' and `string-join' are not inverse on the last newline: "a\n" would be
   ;; read as two lines.  Here every line ends, and a text whose last one does not is not read.
   :parse (lambda (string)
            (cond ((string-empty-p string) nil)
                  ((string-suffix-p "\n" string) (split-string (substring string 0 -1) "\n"))
                  (t (signal 'wrong-type-argument (list 'sinopia-lines string)))))
   :render (lambda (lines) (mapconcat (lambda (line) (concat line "\n")) lines))
   :gen (sinopia-gen-list (sinopia-gen-string "ab \tè")))
  "A text: the string, and the list of its lines.
Every line ends with a newline, the last one too: the empty string is no lines,
and a text that does not end with a newline is not read.")

;;;; Options: ("--all" "--to=x" "--" "a") and what was asked

;; What cannot be read is said by a condition that carries the option, as written without its
;; value: `sinopia-try' makes it (err (sinopia-flags-unknown "--c")), which `pcase' takes
;; apart.  Whoever wants one line still has `error-message-string'.
(define-error 'sinopia-flags-error "Option that cannot be read")
(define-error 'sinopia-flags-unknown "Unknown option" 'sinopia-flags-error)
(define-error 'sinopia-flags-no-value "Option that takes no value" 'sinopia-flags-error)
(define-error 'sinopia-flags-wants-value "Option that wants a value" 'sinopia-flags-error)

(defun sinopia-flags-parse (spec argv)
  "Read the list of arguments ARGV as SPEC says: the list (OPTIONS ARGUMENTS).
SPEC is a list of (NAME KIND DOC): NAME is a symbol, and KIND is `flag' for
--NAME, `value' for --NAME=VALUE and --NAME VALUE, or `values' for the same,
where each one given counts.  OPTIONS is an alist from the names given to t or
to the value, in the order of SPEC; of one given twice the last stays, but
those of `values' all do, in their order.  ARGUMENTS are the others, in their
order; after -- all are.
An option that SPEC does not have signals `sinopia-flags-unknown', a flag with
a value `sinopia-flags-no-value', a value that is not there
`sinopia-flags-wants-value': each with the option, and each a
`sinopia-flags-error'."
  (named-let next ((rest argv) (options nil) (arguments nil))
    (pcase rest
      ((or 'nil `("--" . ,_))
       (list (seq-mapcat (lambda (entry)
                           (let ((given (seq-filter (lambda (option) (eq (car option) (car entry))) options)))
                             (if (eq (nth 1 entry) 'values) (reverse given) (seq-take given 1))))
                         spec)
             (append (reverse arguments) (cdr rest))))
      (`(,(and argument (pred (string-prefix-p "--"))) . ,more)
       (pcase-let* ((equals (string-search "=" argument))
                    (option (substring argument 0 equals))
                    (name (intern (substring option 2)))
                    (value (and equals (substring argument (1+ equals))))
                    (`(,_ ,kind . ,_) (assq name spec)))
         (cond ((and (eq kind 'flag) (not value)) (next more (cons (cons name t) options) arguments))
               ((eq kind 'flag) (signal 'sinopia-flags-no-value (list option)))
               ((and (memq kind '(value values)) value) (next more (cons (cons name value) options) arguments))
               ((and (memq kind '(value values)) more)
                (next (cdr more) (cons (cons name (car more)) options) arguments))
               ((memq kind '(value values)) (signal 'sinopia-flags-wants-value (list option)))
               (t (signal 'sinopia-flags-unknown (list option))))))
      (`(,argument . ,more) (next more options (cons argument arguments))))))

(defun sinopia-flags-show (value)
  "The list of arguments that says VALUE, a list (OPTIONS ARGUMENTS).
The options first, each as one argument, then -- and the others if there are."
  (pcase-let ((`(,options ,arguments) value))
    (append (seq-map (pcase-lambda (`(,name . ,given))
                       (if (eq given t) (format "--%s" name) (format "--%s=%s" name given)))
                     options)
            (and arguments (cons "--" arguments)))))

(defun sinopia-flags-usage (spec &optional indent)
  "The lines that tell the options of SPEC, each after INDENT."
  (mapconcat (pcase-lambda (`(,name ,kind ,doc))
               (format "%s--%s%s  %s\n" (or indent "") name (if (eq kind 'flag) "" "=VALUE") doc))
             spec))

(defun sinopia-flags-codec (name spec)
  "The codec NAME of the command lines that SPEC reads.
It is `sinopia-argv' and then `sinopia-flags-parse': from the string for the
shell to the options, and back."
  (sinopia-codec
   :name name
   :parse (lambda (string)
            (sinopia-flags-parse spec (funcall (sinopia-codec-parse sinopia-argv) string)))
   :render (lambda (value) (sinopia-codec-show sinopia-argv (sinopia-flags-show value)))
   :gen (sinopia-gen-tuple
         (list (sinopia-gen-map
                (lambda (given)
                  (seq-mapcat (pcase-lambda (`((,name ,kind . ,_) (,present ,value ,more)))
                                (and present
                                     (pcase kind
                                       ('flag (list (cons name t)))
                                       ;; Given once and more: that is what `values' is for.
                                       ('values (seq-map (lambda (each) (cons name each))
                                                         (cons value more)))
                                       (_ (list (cons name value))))))
                              (seq-mapn #'list spec given)))
                (sinopia-gen-tuple
                 (seq-map (lambda (_)
                            (sinopia-gen-tuple (list (sinopia-gen-element '(nil t))
                                                     (sinopia-gen-string "ab -='")
                                                     (sinopia-gen-list
                                                      (sinopia-gen-string "ab -='")))))
                          spec)))
               (sinopia-gen-list (sinopia-gen-string "ab -='"))))))

(defconst sinopia-codecs (list sinopia-key sinopia-path sinopia-argv sinopia-lines)
  "The codecs that Sinopia gives.")

(provide 'sinopia-codec)
;;; sinopia-codec.el ends here
