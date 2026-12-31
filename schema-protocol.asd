(defsystem "schema-protocol"
  :version "0.10.2"
  :description "CLOS schema protocol for cl-stack — interchange models, validation, nested schemas"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("closer-mop")

  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "formats")
               (:file "mop")
               (:file "enum")
               (:file "types")
               (:file "protocol")
               (:file "defschema"))
  :in-order-to ((test-op (test-op "schema-protocol/tests"))))

(defsystem "schema-protocol/tests"
  :depends-on ("schema-protocol" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "schema-test")
               (:file "dump-field-test")
               (:file "nil-is-absent-test")
               (:file "validate-value-test")
               (:file "make-schema-test")
               (:file "field-restart-test")
               (:file "validate-field-container-test")
               (:file "validate-object-as-test")
               (:file "or-schema-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
