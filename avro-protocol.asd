(defsystem "avro-protocol"
  :version "0.3.3"
  :description "CLOS Avro binary encode/decode for cl-stack (writer schema required); implements serdes-protocol :avro"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.12.0") "serdes-protocol" (:version "json-protocol" "0.22.0") (:version "binary-protocol" "0.3.0"))
  :properties (:cl-repo (:ci (:with ("schema-protocol-avro"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "schema")
               (:file "codec")
               (:file "protocol")
               (:file "serdes"))
  :in-order-to ((test-op (test-op "avro-protocol/tests"))))

(defsystem "avro-protocol/tests"
  :depends-on ("avro-protocol" (:version "encoding-protocol" "0.12.0") "serdes-protocol" "json-protocol" "binary-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "codec-test")
               (:file "serdes-test")
               (:file "reference-test")
               (:static-file "fixtures/avro-reference.json"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
