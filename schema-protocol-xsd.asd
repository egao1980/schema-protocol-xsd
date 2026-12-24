(defsystem "schema-protocol-xsd"
  :version "0.2.0"
  :description "XSD 1.0/1.1 parse/generate/validate for schema-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("schema-protocol" "closer-mop" "cl-ppcre" (:version "xml-protocol" "0.4.0") "xml-backend-native")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "xml")
               (:file "xpath")
               (:file "document")
               (:file "emit")
               (:file "compile")
               (:file "validate")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "schema-protocol-xsd/tests"))))

(defsystem "schema-protocol-xsd/tests"
  :depends-on ("schema-protocol-xsd" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "xsd-schema-test")
               (:file "validate-test")
               (:file "xsd-11-test")
               (:file "attribute-extension-test")
               (:file "attr-ns-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
