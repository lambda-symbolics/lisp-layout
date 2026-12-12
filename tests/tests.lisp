(defpackage #:lisp-layout/tests
  (:use #:cl)
  (:import-from #:serapeum #:->)
  (:export #:run-tests))

(in-package #:lisp-layout/tests)

(-> test-nested-bindings () t)
(defun test-nested-bindings ()
  "Test that one formatting call aligns outer LET and nested LET* bindings."
  (let* ((input    "(let ((x (let* ((a 1)
                  (long-name 2))
             a))
      (outer-name 3))
  x)")
         (output   (lisp-layout:format-source input))
         (snapshot (lisp-layout:source-snapshot-create output)))
    (assert (= (position #\1 (lisp-layout:source-snapshot-line snapshot 1))
               (position #\2 (lisp-layout:source-snapshot-line snapshot 2))))
    (assert (= (search "(let*" (lisp-layout:source-snapshot-line snapshot 1))
               (position #\3 (lisp-layout:source-snapshot-line snapshot 4))))
    (assert (string= output (lisp-layout:format-source output)))))

(-> test-protected-initializer () t)
(defun test-protected-initializer ()
  "Test that indentation shifts preserve tokens and comments in a multiline initializer."
  (let ((input    "(let ((x (list \"line one
   line two\"
          #|note
  #| nested |#
    end |# |an atom
   with spaces|
       tail))
      (longer '(b)))
  x)")
        (expected "(let ((x      (list \"line one
   line two\"
               #|note
  #| nested |#
    end |# |an atom
   with spaces|
            tail))
      (longer '(b)))
  x)"))
    (assert (string= expected (lisp-layout:format-source input)))
    (assert (string= expected (lisp-layout:format-source expected)))))

(-> test-keyword-prefixes () t)
(defun test-keyword-prefixes ()
  "Test that keyword values align at their reader prefixes without changes to the tokens."
  (let* ((input    "(make-entry :x #'car
            :longer-name #+feature '(a #\\()
            :p #p\"x\")")
         (output   (lisp-layout:format-source input))
         (snapshot (lisp-layout:source-snapshot-create output)))
    (flet ((line-text (line)
             "Return the formatted text of LINE."
             (lisp-layout:source-snapshot-line snapshot line)))
      (assert (= (position #\# (line-text 1)) (position #\# (line-text 2)) (position #\# (line-text 3))))
      (assert (search "#'car" (line-text 1)))
      (assert (search "#+feature '(a #\\()" (line-text 2)))
      (assert (search "#p\"x\"" (line-text 3))))
    (assert (string= output (lisp-layout:format-source output)))))

(-> test-shared-lines () t)
(defun test-shared-lines ()
  "Test that gaps next to comments and after earlier multiline siblings are excluded."
  (let ((input    "(let ((x (list
         1)) (late 2)
      (comment #|keep|# 4)
      (longer 3))
  x)")
        (expected "(let ((x      (list
              1)) (late 2)
      (comment #|keep|# 4)
      (longer 3))
  x)"))
    (assert (string= expected (lisp-layout:format-source input)))
    (assert (string= expected (lisp-layout:format-source expected)))))

(-> test-source-snapshot () t)
(defun test-source-snapshot ()
  "Test that offsets and prefixes are available for incomplete source."
  (assert (null (lisp-layout:source-parse "'")))
  (let* ((text     "#!script
'(foo \"a
  b\" ;note")
         (snapshot (lisp-layout:source-snapshot-create text))
         (node     (first (lisp-layout:source-snapshot-nodes snapshot)))
         (ranges   (lisp-layout:source-snapshot-string-ranges snapshot)))
    (assert (equal (lisp-layout:source-node-prefixes node) '("'")))
    (assert (= (lisp-layout:source-node-prefix-start node)
               (lisp-layout:source-snapshot-line-offset snapshot 2)))
    (assert (equal (mapcar #'lisp-layout:source-comment-text (lisp-layout:source-snapshot-comments snapshot))
                   '("#!script" ";note")))
    (assert (destructuring-bind ((start end)) ranges
              (string= (subseq text start end) "\"a
  b\"")))
    (assert (string= (lisp-layout:source-edits-apply text
                                                   (list (list 0 2 ";;") (list (length text) (length text) ")")))
                     ";;script
'(foo \"a
  b\" ;note)"))))

(-> test-invalid-arguments () t)
(defun test-invalid-arguments ()
  "Test that invalid arguments and edit bounds signal TYPE-ERROR."
  (dolist (call (list (list 'lisp-layout:format-source 42)
                     (list 'lisp-layout:source-parse nil)
                     (list 'lisp-layout:source-snapshot-create '(:text))
                     (list 'lisp-layout:source-snapshot-line (lisp-layout:source-snapshot-create "a") 2)
                     (list 'lisp-layout:source-edits-apply "a" '((0 2 "b")))))
    (assert (handler-case (progn (apply (first call) (rest call)) nil)
              (type-error () t)))))

(-> test-dispatch-prefixes () t)
(defun test-dispatch-prefixes ()
  "Count each dispatch literal as one form and align at its first prefix."
  (let* ((text  "#C(1 2) #s(box :x 1) #1=(a . #1#) #2A((1)) #3(x) #16rff")
         (nodes (lisp-layout:source-parse text)))
    (assert (equal (mapcar #'lisp-layout:source-node-prefixes nodes)
                   '(("#C") ("#s") ("#1=") ("#2A") ("#3") nil)))
    (assert (equal (mapcar #'lisp-layout:source-node-text nodes)
                   '("(1 2)" "(box :x 1)" "(a . #1#)" "((1))" "(x)" "#16rff")))
    (assert (= (search "#1=" text) (lisp-layout:source-node-prefix-start (third nodes))))
    (assert (string= "#1#" (lisp-layout:source-node-text
                            (third (lisp-layout:source-node-children (third nodes)))))))
  (let ((input    "(let ((x #C(1 2))
      (longer 3)) x)")
        (expected "(let ((x      #C(1 2))
      (longer 3)) x)"))
    (assert (string= expected (lisp-layout:format-source input)))
    (assert (string= expected (lisp-layout:format-source expected)))))

(-> test-keyword-eligibility () t)
(defun test-keyword-eligibility ()
  "Exclude duplicate names on a line and names following earlier values."
  (let* ((input "(f :x 1
   :a 2 :b 3
   :c (f
        4) :d 5
   :e
   6 :f 7
   :longer 8)")
         (group (first (lisp-layout:source-alignment-groups (lisp-layout:source-snapshot-create input)))))
    (assert (equal (loop for (name) in (getf group :pairs)
                         collect (lisp-layout:source-node-text name))
                   '(":x" ":c" ":longer")))))

(-> test-prefix-continuations () t)
(defun test-prefix-continuations ()
  "Shift every continuation after a standalone quote except string contents."
  (let ((input    "(f :x '
       (list
        \"first
  second\")
   :longer 2)")
        (expected "(f :x      '
            (list
             \"first
  second\")
   :longer 2)"))
    (assert (string= expected (lisp-layout:format-source input)))
    (assert (string= expected (lisp-layout:format-source expected)))))

(-> run-tests () boolean)
(defun run-tests ()
  "Run the Lisp Layout behavioral tests."
  (test-nested-bindings)
  (test-protected-initializer)
  (test-keyword-prefixes)
  (test-dispatch-prefixes)
  (test-prefix-continuations)
  (test-shared-lines)
  (test-keyword-eligibility)
  (test-source-snapshot)
  (test-invalid-arguments)
  t)
