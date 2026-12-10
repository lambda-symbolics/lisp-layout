(defpackage #:lisp-layout
  (:use #:cl)
  (:import-from #:serapeum #:->)
  (:documentation "A library for inspecting Lisp source and aligning multiline binding and keyword values.")
  (:export
   #:format-source
   #:source-alignment-groups
   #:source-align-once
   ;; Source snapshots
   #:source-snapshot
   #:source-snapshot-create
   #:source-snapshot-text
   #:source-snapshot-lines
   #:source-snapshot-line
   #:source-snapshot-line-offset
   #:source-snapshot-nodes
   #:source-snapshot-comments
   #:source-snapshot-release
   #:source-snapshot-protected-lines
   #:source-snapshot-string-ranges
   ;; Syntax
   #:source-parse
   #:source-node
   #:source-node-text
   #:source-node-start
   #:source-node-end
   #:source-node-line
   #:source-node-column
   #:source-node-end-line
   #:source-node-prefix-start
   #:source-node-prefix-line
   #:source-node-prefix-column
   #:source-node-prefixes
   #:source-node-children
   #:source-node-list-p
   #:source-node-atom-p
   #:source-node-string-p
   #:source-node-name
   #:source-node-operator
   #:source-node-keyword-p
   #:source-node-walk
   #:source-comment-line
   #:source-comment-column
   #:source-comment-end-line
   #:source-comment-text
   ;; Text edits
   #:source-text-blank-character-p
   #:source-text-blank-between-p
   #:source-edits-apply
   #:source-shift-edits
   #:source-edit-groups-apply))
