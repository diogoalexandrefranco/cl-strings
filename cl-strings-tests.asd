(defsystem #:cl-strings-tests
  :name "cl-strings-tests"
  :version "0.0.1"
  :description "The tests for the cl-strings system"
  :author "Diogo Franco"
  :license "MIT"
  :depends-on (#:cl-strings #:prove)
  :components ((:static-file "tests.lisp"))
  :perform (test-op (op c)
                    (declare (ignore op c))
                    (unless (uiop:symbol-call :prove :run
                                              (asdf:system-relative-pathname :cl-strings-tests "tests.lisp"))
                      (error "cl-strings tests failed."))))
