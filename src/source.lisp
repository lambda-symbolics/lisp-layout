(in-package #:lisp-layout)

;;;; -- Source Snapshots --

(defclass source-snapshot ()
  ((text
    :initarg       :text
    :reader        source-snapshot-text
    :type          string
    :documentation "The complete source text.")
   (lines
    :reader        source-snapshot--lines
    :documentation "The vector of lines, computed when first needed.")
   (offsets
    :reader        source-snapshot--offsets
    :documentation "The character offset of each line, computed when first needed.")
   (nodes
    :reader        source-snapshot--nodes
    :documentation "The top-level source nodes, computed when first needed.")
   (comments
    :reader        source-snapshot--comments
    :documentation "The source comments, computed when first needed."))
  (:documentation "A string and its lazily computed source layout."))

(-> source-snapshot-create (string) (values source-snapshot &optional))
(defun source-snapshot-create (text)
  "Return a snapshot of TEXT. Treat text, lines and nodes read from it as read-only."
  (check-type text string)
  (make-instance 'source-snapshot :text (copy-seq text)))

(-> source-snapshot-lines (source-snapshot) simple-vector)
(defun source-snapshot-lines (snapshot)
  "Return SNAPSHOT's lines. The text after the last newline is the last line."
  (check-type snapshot source-snapshot)
  (unless (slot-boundp snapshot 'lines)
    (setf (slot-value snapshot 'lines)
          (coerce (uiop:split-string (source-snapshot-text snapshot) :separator '(#\Newline))
                  'simple-vector)))
  (source-snapshot--lines snapshot))

(-> source-snapshot-release (source-snapshot) null)
(defun source-snapshot-release (snapshot)
  "Drop SNAPSHOT's cached layout and keep its text."
  (check-type snapshot source-snapshot)
  (dolist (slot '(lines offsets nodes comments))
    (slot-makunbound snapshot slot))
  nil)

(-> source-snapshot-line (source-snapshot (integer 1)) string)
(defun source-snapshot-line (snapshot line)
  "Return line LINE of SNAPSHOT, counting from one."
  (aref (source-snapshot-lines snapshot) (source-snapshot--line-index snapshot line)))

(-> source-snapshot-line-offset (source-snapshot (integer 1)) (integer 0))
(defun source-snapshot-line-offset (snapshot line)
  "Return the character offset where LINE starts in SNAPSHOT."
  (let ((index (source-snapshot--line-index snapshot line)))
    (unless (slot-boundp snapshot 'offsets)
      (let ((offset 0))
        (setf (slot-value snapshot 'offsets)
              (map 'simple-vector
                   (lambda (text)
                     (prog1 offset
                       (incf offset (1+ (length text)))))
                   (source-snapshot-lines snapshot)))))
    (aref (source-snapshot--offsets snapshot) index)))

(-> source-snapshot-nodes (source-snapshot) list)
(defun source-snapshot-nodes (snapshot)
  "Return SNAPSHOT's top-level source nodes."
  (source-snapshot--parse snapshot)
  (source-snapshot--nodes snapshot))

(-> source-snapshot-comments (source-snapshot) list)
(defun source-snapshot-comments (snapshot)
  "Return SNAPSHOT's comments in source order."
  (source-snapshot--parse snapshot)
  (source-snapshot--comments snapshot))

(-> source-snapshot-protected-lines (source-snapshot) hash-table)
(defun source-snapshot-protected-lines (snapshot)
  "Return the set of lines whose leading whitespace is inside a token or block comment."
  (let ((lines (make-hash-table)))
    (source-snapshot--walk-tokens
     snapshot
     (lambda (node)
       (loop for line from (1+ (source-node-line node)) to (source-node-end-line node)
             do (setf (gethash line lines) t))))
    (dolist (comment (source-snapshot-comments snapshot))
      (loop for line from (1+ (source-comment-line comment)) to (source-comment-end-line comment)
            do (setf (gethash line lines) t)))
    lines))

(-> source-snapshot-string-ranges (source-snapshot) list)
(defun source-snapshot-string-ranges (snapshot)
  "Return the (START END) character offsets of SNAPSHOT's string literals in source order."
  (let ((ranges nil))
    (source-snapshot--walk-tokens
     snapshot
     (lambda (node)
       (when (source-node-string-p node)
         (push (list (source-node-start node) (source-node-end node)) ranges))))
    (nreverse ranges)))


;;;; -- Edits --

(-> source-edits-apply (string list) string)
(defun source-edits-apply (text edits)
  "Apply non-overlapping (START END REPLACEMENT) edits to TEXT.

Offsets are zero-based character offsets into the original TEXT, with END exclusive."
  (check-type text string)
  (check-type edits list)
  (let ((limit (length text)))
    (dolist (edit edits)
      (check-type edit (cons (integer 0) (cons (integer 0) (cons string null))))
      (destructuring-bind (start end replacement) edit
        (declare (ignore replacement))
        (unless (<= start limit)
          (error 'type-error :datum start :expected-type `(integer 0 ,limit)))
        (unless (<= start end limit)
          (error 'type-error :datum end :expected-type `(integer ,start ,limit)))))
    (let ((ordered (stable-sort (copy-list edits) #'< :key #'first)))
      (if (null ordered)
          text
          (with-output-to-string (stream)
            (let ((offset 0))
              (dolist (edit ordered)
                (destructuring-bind (start end replacement) edit
                  (unless (<= offset start)
                    (error 'type-error :datum start :expected-type `(integer ,offset ,limit)))
                  (write-string text stream :start offset :end start)
                  (write-string replacement stream)
                  (setf offset end)))
              (write-string text stream :start offset)))))))

(-> source-shift-edits
    (source-snapshot &key (:first-line (integer 1)) (:last-line (integer 1)) (:delta integer)
                         (:protected (or null hash-table)))
    list)
(defun source-shift-edits (snapshot &key first-line last-line delta protected)
  "Return edits moving lines FIRST-LINE through LAST-LINE right by DELTA columns.

Move leading spaces only. Leave blank lines and lines in PROTECTED alone."
  (check-type snapshot source-snapshot)
  (check-type first-line (integer 1))
  (check-type last-line (integer 1))
  (check-type delta integer)
  (check-type protected (or null hash-table))
  (loop for line from first-line to last-line
        for text = (source-snapshot-line snapshot line)
        for indentation = (or (position #\Space text :test-not #'char=) (length text))
        for offset = (source-snapshot-line-offset snapshot line)
        unless (or (zerop delta)
                   (= indentation (length text))
                   (and protected (gethash line protected)))
          collect (list offset (+ offset indentation)
                        (make-string (max 0 (+ indentation delta))
                                     :initial-element #\Space))))

(-> source-edit-groups-apply (string list) string)
(defun source-edit-groups-apply (text groups)
  "Apply each group's edits unless its inclusive line range overlaps an earlier group.

Each group is a plist of :FIRST-LINE, :LAST-LINE and :EDITS."
  (check-type text string)
  (check-type groups list)
  (let ((taken nil)
        (edits nil))
    (dolist (group groups)
      (let ((first (getf group :first-line))
            (last  (getf group :last-line)))
        (check-type first (integer 1))
        (check-type last (integer 1))
        (unless (<= first last)
          (error 'type-error :datum last :expected-type `(integer ,first)))
        (unless (some (lambda (range)
                        (and (<= first (second range)) (<= (first range) last)))
                      taken)
          (push (list first last) taken)
          (setf edits (append (getf group :edits) edits)))))
    (source-edits-apply text edits)))

(-> source-text-blank-between-p (source-snapshot (integer 0) (integer 0)) boolean)
(defun source-text-blank-between-p (snapshot start end)
  "Return true if the range from START to END in SNAPSHOT contains only whitespace."
  (check-type snapshot source-snapshot)
  (check-type start (integer 0))
  (check-type end (integer 0))
  (let* ((text  (source-snapshot-text snapshot))
         (limit (length text)))
    (unless (<= start limit)
      (error 'type-error :datum start :expected-type `(integer 0 ,limit)))
    (unless (<= start end limit)
      (error 'type-error :datum end :expected-type `(integer ,start ,limit)))
    (null (find-if-not #'source-text-blank-character-p text :start start :end end))))


;;;; -- Private Functions --

(-> source-snapshot--line-index (source-snapshot (integer 1)) (integer 0))
(defun source-snapshot--line-index (snapshot line)
  "Return the zero-based index of LINE in SNAPSHOT."
  (check-type line (integer 1))
  (let ((count (length (source-snapshot-lines snapshot))))
    (unless (<= line count)
      (error 'type-error :datum line :expected-type `(integer 1 ,count)))
    (1- line)))

(-> source-snapshot--parse (source-snapshot) null)
(defun source-snapshot--parse (snapshot)
  "Parse SNAPSHOT's text once, recording its nodes and comments."
  (check-type snapshot source-snapshot)
  (unless (slot-boundp snapshot 'nodes)
    (multiple-value-bind (nodes comments) (source-parse (source-snapshot-text snapshot))
      (setf (slot-value snapshot 'nodes)    nodes
            (slot-value snapshot 'comments) comments)))
  nil)

(-> source-snapshot--walk-tokens (source-snapshot function) null)
(defun source-snapshot--walk-tokens (snapshot function)
  "Call FUNCTION on each atom and string, including nodes in feature expressions."
  (labels ((walk (node)
             "Visit prefixes before the node's own text."
             (dolist (prefix (source-node-prefixes node))
               (when (and (consp prefix) (second prefix))
                 (walk (second prefix))))
             (if (source-node-list-p node)
                 (mapc #'walk (source-node-children node))
                 (funcall function node))))
    (mapc #'walk (source-snapshot-nodes snapshot)))
  nil)
