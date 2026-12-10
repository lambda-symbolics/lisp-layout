(asdf:defsystem #:lisp-layout
  :description "A library for inspecting Lisp source and aligning multiline values."
  :author      "Lambda Symbolics OÜ"
  :license     "COLL-Attribution"
  :version     "0.1.0"
  :serial      t
  :depends-on  (#:serapeum)
  :components  ((:module     "src"
                 :serial     t
                 :components ((:file "package")
                              (:file "syntax")
                              (:file "source")
                              (:file "alignment"))))
  :in-order-to ((asdf:test-op (asdf:test-op #:lisp-layout/tests))))

(asdf:defsystem #:lisp-layout/tests
  :description "Tests for Lisp Layout."
  :depends-on  (#:lisp-layout)
  :components  ((:module     "tests"
                 :components ((:file "tests"))))
  :perform     (asdf:test-op (operation component)
                 (declare (ignore operation component))
                 (uiop:symbol-call '#:lisp-layout/tests '#:run-tests)))
