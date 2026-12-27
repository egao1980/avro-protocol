(in-package #:avro-protocol/tests)

;;; Frozen fastavro output: tests/fixtures/avro-reference.json
;;; (tools/gen-avro-reference.py). Schemas are parsed through json-protocol.

(defun %hex (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun %reference-cases ()
  (let* ((path (asdf:system-relative-pathname
                "avro-protocol" "tests/fixtures/avro-reference.json"))
         (doc (json-protocol:decode
               (uiop:read-file-string path :external-format :utf-8))))
    (coerce (gethash "cases" doc) 'list)))

(defun %reference-hex (c)
  "Writer bytes and resolved bytes for case C, as hex strings."
  (let* ((writer (gethash "writer" c))
         (reader (let ((r (gethash "reader" c)))
                   (if (eq r :null) nil r)))
         (octets (encode (gethash "datum" c) :schema writer))
         (back (decode octets :schema writer :reader-schema reader))
         (again (encode back :schema (or reader writer))))
    (values (%hex octets) (%hex again))))

(deftest fastavro-reference
  (let ((cases (%reference-cases))
        (agree 0))
    (ok (= 32 (length cases)))
    (dolist (c cases)
      (let ((name (gethash "name" c))
            (want-error (gethash "error" c)))
        (handler-case
            (multiple-value-bind (hex resolved) (%reference-hex c)
              (when (and (not want-error)
                         (string= (gethash "hex" c) hex)
                         (string= (gethash "resolved_hex" c) resolved))
                (incf agree))
              (ok (string= (gethash "hex" c) hex)
                  (format nil "~A: writer bytes" name))
              (if want-error
                  (ng t (format nil "~A: fastavro signals ~A, we read ~A" name want-error resolved))
                  (ok (string= (gethash "resolved_hex" c) resolved)
                      (format nil "~A: resolved bytes" name))))
          (avro-decode-error (e)
            (if want-error
                (progn (incf agree)
                  (pass (format nil "~A: ~A as fastavro" name want-error)))
                (ng t (format nil "~A: ~A" name e))))
          (avro-error (e)
            (ng t (format nil "~A: ~A" name e))))))
    (format t "~&fastavro reference: ~D of ~D agree~%" agree (length cases))))

(deftest schema-json-surrogate-pair
  (let* ((schema (parse-schema "{\"type\":\"record\",\"name\":\"S\",\"fields\":[{\"name\":\"s\",\"type\":\"string\",\"default\":\"\\ud83d\\ude00\"}]}"))
         (tree (schema-json schema))
         (default (gethash "default" (aref (gethash "fields" tree) 0))))
    (ok (equalp #(#x1F600) (coerce (encoding-protocol:string-code-points default) 'vector)))))

(deftest schema-json-bad-json
  (ok (signals (parse-schema "{\"type\":") 'avro-schema-error))
  (ok (signals (parse-schema "\"string\" x") 'avro-schema-error)))

(deftest bytes-default-past-latin1
  ;; Avro spec: a bytes/fixed default is a string of code points 0-255.
  (ok (signals (encode (make-hash-table :test #'equal)
                       :schema "{\"type\":\"record\",\"name\":\"B\",\"fields\":[{\"name\":\"b\",\"type\":\"bytes\",\"default\":\"\\u20ac\"}]}")
               'avro-schema-error))
  (ok (signals (encode (make-hash-table :test #'equal)
                       :schema "{\"type\":\"record\",\"name\":\"F\",\"fields\":[{\"name\":\"f\",\"type\":{\"type\":\"fixed\",\"name\":\"F2\",\"size\":2},\"default\":\"abc\"}]}")
               'avro-schema-error)))
