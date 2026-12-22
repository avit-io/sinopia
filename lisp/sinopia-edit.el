;;; sinopia-edit.el --- The effect as a value, and the one place where it happens  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A command reads, computes, and changes.  Here the three are apart.  `sinopia-snapshot-read'
;; reads the buffer into a value.  A plan is a function from the snapshot to an edit, and an edit is
;; a value too: replacements, each with the positions it had in the snapshot.  Nothing has
;; changed yet.  `sinopia-edit-apply' is the only function that touches the buffer.
;;
;; What an edit means is said without a buffer: `sinopia-edit-denote', from a string to a
;; string.  The law of `sinopia-edit-apply' is that it does to the buffer what the meaning does
;; to the string.  So a plan is tested on strings, and the effect is tested once, for every
;; command there will be.
;;
;; Edits of the same snapshot that do not overlap can be put together, in any order:
;; `sinopia-edit-merge'.
;;
;; An edit is a list, and a list can be built by anyone: `sinopia-edit-p' says whether one is an
;; edit, and the two eliminators ask it before they take anything apart.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)

;;;; Reading

(cl-defstruct (sinopia-snapshot
               (:constructor sinopia-snapshot
                             (&key text (start 1) (point start) region (mode 'fundamental-mode)))
               (:copier nil))
  "What a command may know of the buffer, as a value.
TEXT is the accessible text and START the position of its first character;
POINT is the point; REGION is (BEG . END) if the region is active, or nil; MODE
is the major mode."
  (text nil :read-only t)
  (start nil :read-only t)
  (point nil :read-only t)
  (region nil :read-only t)
  (mode nil :read-only t))

(defun sinopia-snapshot-read ()
  "Read the current buffer into a snapshot.
This is where the buffer is read, and only here."
  (sinopia-snapshot
   :text (buffer-substring-no-properties (point-min) (point-max))
   :start (point-min)
   :point (point)
   :region (and (use-region-p) (cons (region-beginning) (region-end)))
   :mode major-mode))

(defun sinopia-snapshot-substring (snapshot beg end)
  "The text of SNAPSHOT between the buffer positions BEG and END."
  (let ((start (sinopia-snapshot-start snapshot)))
    (substring (sinopia-snapshot-text snapshot) (- beg start) (- end start))))

;;;; Edits

(defconst sinopia-edit-none nil
  "The edit that changes nothing.")

(defun sinopia-edit (beg end new)
  "The edit that puts NEW in place of the text between the positions BEG and END.
With BEG equal to END it inserts.  The positions are those of the snapshot."
  (if (and (integerp beg) (integerp end) (<= beg end) (stringp new))
      (list (list beg end new))
    (signal 'wrong-type-argument (list 'sinopia-edit beg end new))))

(defun sinopia-edit--before-p (one other)
  "Whether the replacement ONE comes before OTHER: by beginning, then by end."
  (pcase-let ((`(,beg1 ,end1 . ,_) one) (`(,beg2 ,end2 . ,_) other))
    (or (< beg1 beg2) (and (= beg1 beg2) (< end1 end2)))))

(defun sinopia-edit--clash (edit)
  "The first two replacements of EDIT, sorted, that touch the same text; or nil.
Two insertions at the same position clash too: which comes first would not be
said."
  (seq-some (pcase-lambda (`(,one ,other))
              (pcase-let ((`(,beg1 ,end1 . ,_) one) (`(,beg2 ,end2 . ,_) other))
                (and (or (> end1 beg2) (and (= beg1 beg2) (= end1 end2)))
                     (list one other))))
            (seq-mapn #'list edit (cdr edit))))

(defun sinopia-edit-p (value)
  "Whether VALUE is an edit: replacements in order, none touching the next.
Each is a list (BEG END NEW): two positions, BEG no greater than END, and a
string.  It is what `sinopia-edit' and `sinopia-edit-merge' build."
  (and (proper-list-p value)
       (seq-every-p (lambda (replacement)
                      (pcase replacement
                        (`(,(and beg (pred integerp)) ,(and end (pred integerp)) ,(pred stringp))
                         (<= beg end))))
                    value)
       ;; Replacements out of order clash too: the end of one is past the beginning of the next.
       (not (sinopia-edit--clash value))))

(defun sinopia-edit-merge (one other)
  "Put the edits ONE and OTHER, of the same snapshot, together: a result.
It is (ok EDIT), or (err (overlap A B)) if the replacements A and B clash."
  (let* ((edit (seq-sort #'sinopia-edit--before-p (append one other)))
         (clash (sinopia-edit--clash edit)))
    (if clash
        (sinopia-err (cons 'overlap clash))
      (sinopia-ok edit))))

(defun sinopia-edit--checked (value)
  "VALUE if it is an edit; otherwise (wrong-type-argument sinopia-edit-p VALUE).
Building an edit checks nothing, a list is a list: who takes one apart asks,
as `car' asks whether it was given a list."
  (if (sinopia-edit-p value)
      value
    (signal 'wrong-type-argument (list 'sinopia-edit-p value))))

(defun sinopia-edit-denote (edit text &optional start)
  "What EDIT means: the string that TEXT becomes.
START is the position of the first character of TEXT, 1 if not given.
What is not an edit is refused: see `sinopia-edit-p'."
  (let ((start (or start 1)))
    ;; From the last replacement to the first, so that the positions still hold.
    (seq-reduce (pcase-lambda (string `(,beg ,end ,new))
                  (concat (substring string 0 (- beg start)) new (substring string (- end start))))
                (reverse (sinopia-edit--checked edit))
                text)))

;;;; The effect

(defun sinopia-edit-apply (edit)
  "Do EDIT to the current buffer.
This is where the buffer changes, and only here.  The point stays on its text,
and if something goes wrong halfway nothing has changed.  What is not an edit
is refused before anything changes: see `sinopia-edit-p'."
  (let ((edit (sinopia-edit--checked edit)))
    (atomic-change-group
      (save-excursion
        (seq-do (pcase-lambda (`(,beg ,end ,new))
                  (goto-char beg)
                  (delete-region beg end)
                  (insert new))
                (reverse edit))))))

(defun sinopia-edit-command (plan)
  "Read the buffer, compute, change it: PLAN takes the snapshot and gives the edit."
  (sinopia-edit-apply (funcall plan (sinopia-snapshot-read))))

;;;; For the laws

(defun sinopia-gen-edit (text &optional start)
  "A generator of edits of TEXT, with replacements that do not clash.
START is the position of the first character of TEXT, 1 if not given."
  (let ((start (or start 1)))
    (sinopia-gen-map
     (lambda (cuts)
       ;; Distinct positions in order, taken two by two: ranges that do not overlap or repeat.
       (named-let next ((positions (seq-sort #'< (seq-uniq (seq-map #'car cuts))))
                        (news (seq-map #'cadr cuts))
                        (edit nil))
         (pcase positions
           (`(,beg ,end . ,rest)
            (next rest (cdr news) (append edit (sinopia-edit beg end (car news)))))
           ;; One position left over: an insertion there.
           (`(,position) (append edit (sinopia-edit position position (car news))))
           (_ edit))))
     (sinopia-gen-list
      (sinopia-gen-tuple
       (list (sinopia-gen-map (lambda (n) (+ start (min n (length text)))) (sinopia-gen-nat))
             (sinopia-gen-string)))))))

(provide 'sinopia-edit)
;;; sinopia-edit.el ends here
