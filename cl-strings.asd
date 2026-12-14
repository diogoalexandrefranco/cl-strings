(defsystem #:cl-strings
  :name "cl-strings"
  :version "0.0.1"
  :description "A set of utilities for manipulating strings in CL."
  :author "Diogo Franco"
  :license "MIT"
  :serial t
  :components ((:file "package")
               (:file "cl-strings"))
  :in-order-to ((test-op (test-op #:cl-strings-tests))))
