(in-package #:lisp-layout)

;;;; -- Alignment --

(defparameter *source-binding-operators* '("let" "let*")
  "Operators whose binding values are aligned.")

(-> format-source (string) string)
(defun format-source (text)
  "Align multiline binding and keyword values in TEXT and return the resulting string."
  (check-type text string)
  ;; Groups are applied outermost first. A later group cannot move a name
  ;; or the gap before a value in an earlier group: a pair is excluded if
  ;; it follows an earlier multiline sibling on the same line. Each pass
  ;; therefore aligns at least the first group that is out of alignment.
  (loop
    (let ((next (source-align-once (source-snapshot-create text))))
      (when (string= text next)
        (return text))
      (setf text next))))

(-> source-alignment-groups (source-snapshot) list)
(defun source-alignment-groups (snapshot)
  "Return alignment groups in outer-first source order.

Each group has :PAIRS, a list of (NAME VALUE) nodes, and :COLUMN, their target."
  (let ((groups nil))
    (dolist (top (source-snapshot-nodes snapshot))
      (source-node-walk
       top
       (lambda (node)
         (when (and (source-node-list-p node) (null (source-node-prefixes node)))
           (let* ((children (source-node-children node))
                  (group    (if (member (source-node-operator node) *source-binding-operators* :test #'equal)
                                (source-alignment--bindings snapshot (second children))
                                (source-alignment--group snapshot (source-alignment--keyword-pairs children)
                                                         children))))
             (when group
               (push group groups)))))))
    (nreverse groups)))

(-> source-align-once (source-snapshot) string)
(defun source-align-once (snapshot)
  "Align non-overlapping groups from SNAPSHOT, deferring overlapping groups."
  (let ((protected (source-snapshot-protected-lines snapshot)))
    (source-edit-groups-apply
     (source-snapshot-text snapshot)
     (loop for group in (source-alignment-groups snapshot)
           for column = (getf group :column)
           for pairs = (remove-if (lambda (pair)
                                    (= (source-node-prefix-column (second pair)) column))
                                  (getf group :pairs))
           when pairs
             collect (list :first-line (source-node-line (first (first pairs)))
                           :last-line  (reduce #'max pairs :key (lambda (pair)
                                                                  (source-node-end-line (second pair))))
                           :edits      (loop for (name value) in pairs
                                             append (source-alignment--edits snapshot name value
                                                                              :column column
                                                                              :protected protected)))))))


;;;; -- Private Functions --

(-> source-alignment--bindings (source-snapshot t) (or null list))
(defun source-alignment--bindings (snapshot bindings)
  "Return the group of ordinary two-element LET bindings."
  (when (and (source-node-list-p bindings) (null (source-node-prefixes bindings)))
    (let ((siblings (source-node-children bindings)))
      (source-alignment--group
       snapshot
       (loop for binding in siblings
             for children = (source-node-children binding)
             when (and (source-node-list-p binding)
                       (null (source-node-prefixes binding))
                       (= 2 (length children))
                       (source-node-atom-p (first children))
                       (null (source-node-prefixes (first children))))
               collect children)
       siblings))))

(-> source-alignment--keyword-pairs (list) list)
(defun source-alignment--keyword-pairs (children)
  "Return the (KEYWORD VALUE) pairs among CHILDREN."
  (let ((pairs nil))
    (loop while children
          do (let ((name  (first children))
                   (value (second children)))
               (if (and (source-node-keyword-p name) value)
                   (progn
                     (push (list name value) pairs)
                     (setf children (nthcdr 2 children)))
                   (setf children (rest children)))))
    (nreverse pairs)))

(-> source-alignment--group (source-snapshot list list) (or null list))
(defun source-alignment--group (snapshot pairs siblings)
  "Return a group if at least two PAIRS can align without touching earlier siblings."
  (unless (rest pairs)
    (return-from source-alignment--group nil))
  ;; Pairs and siblings are both in source order. Stop before a binding's
  ;; wrapper rather than treating it as an earlier multiline sibling.
  (let ((counts         (make-hash-table))
        (previous-value nil)
        (blocked-line   nil)
        (eligible       nil))
    (dolist (pair pairs)
      (incf (gethash (source-node-line (first pair)) counts 0)))
    (dolist (pair pairs)
      (destructuring-bind (name value) pair
        (loop for sibling = (first siblings)
              until (or (null sibling) (eq sibling name)
                        (and (source-node-list-p sibling) (eq name (first (source-node-children sibling)))))
              do (when (or (< (source-node-prefix-line sibling) (source-node-end-line sibling))
                           (source-node-keyword-p sibling)
                           (eq sibling previous-value))
                   (setf blocked-line (source-node-end-line sibling)))
                 (pop siblings))
        (setf previous-value value)
        (let ((line (source-node-line name)))
          (when (and (= line (source-node-end-line name) (source-node-prefix-line value))
                     (= 1 (gethash line counts))
                     (not (eql line blocked-line))
                     (source-text-blank-between-p snapshot (source-node-end name)
                                                  (source-node-prefix-start value)))
            (push pair eligible)))))
    (when (rest eligible)
      (setf eligible (nreverse eligible))
      (list :pairs  eligible
            :column (1+ (reduce #'max eligible :key (lambda (pair)
                                                      (source-alignment--name-end (first pair)))))))))

(-> source-alignment--name-end (source-node) (integer 0))
(defun source-alignment--name-end (name)
  "Return the column just after the single-line NAME node."
  (+ (source-node-column name) (length (source-node-text name))))

(-> source-alignment--edits (source-snapshot source-node source-node
                            &key (:column (integer 0)) (:protected hash-table))
    list)
(defun source-alignment--edits (snapshot name value &key column protected)
  "Move VALUE to COLUMN and shift its unprotected continuation lines."
  (cons (list (source-node-end name)
              (source-node-prefix-start value)
              (make-string (- column (source-alignment--name-end name)) :initial-element #\Space))
        (source-shift-edits snapshot
                            :first-line (1+ (source-node-prefix-line value))
                            :last-line  (source-node-end-line value)
                            :delta      (- column (source-node-prefix-column value))
                            :protected  protected)))
