(defsystem #:cl-strings-tests
  :name "cl-strings-tests"
  :version "0.0.1"
  :description "The tests for the cl-strings system"
  :author "Diogo Franco"
  :license "MIT"
  :depends-on (#:cl-strings)
  :components ((:file "tests"))
  :perform (test-op (op c)
                    (declare (ignore op c))
                    (unless (uiop:symbol-call :cl-strings-tests :run-tests)
                      (error "cl-strings tests failed."))))
