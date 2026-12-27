(in-package #:avro-protocol/tests)

(defun %ht (&rest plist)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on plist by #'cddr
          do (setf (gethash k ht) v))
    ht))

(deftest primitive-roundtrip
  (dolist (pair '(("\"null\"" :null)
                  ("\"boolean\"" t)
                  ("\"boolean\"" nil)
                  ("\"int\"" 42)
                  ("\"int\"" -7)
                  ("\"long\"" 1000000)
                  ("\"string\"" "hi")))
    (destructuring-bind (schema value) pair
      (ok (equalp value (decode (encode value :schema schema) :schema schema))
          (format nil "~A ~S" schema value)))))

(deftest record-roundtrip
  (let* ((schema "{\"type\":\"record\",\"name\":\"User\",\"fields\":[{\"name\":\"id\",\"type\":\"long\"},{\"name\":\"name\",\"type\":\"string\"}]}")
         (value (%ht "id" 1 "name" "ada"))
         (back (decode (encode value :schema schema) :schema schema)))
    (ok (= 1 (gethash "id" back)))
    (ok (string= "ada" (gethash "name" back)))))

(deftest union-null-string
  (let* ((schema "[\"null\",\"string\"]")
         (a (decode (encode :null :schema schema) :schema schema))
         (b (decode (encode "x" :schema schema) :schema schema)))
    (ok (eq :null a))
    (ok (string= "x" b))))

(deftest array-and-map
  (let* ((as "{\"type\":\"array\",\"items\":\"int\"}")
         (ms "{\"type\":\"map\",\"values\":\"string\"}")
         (arr (decode (encode #(1 2 3) :schema as) :schema as))
         (mp (decode (encode (%ht "a" "b") :schema ms) :schema ms)))
    (ok (equalp #(1 2 3) arr))
    (ok (string= "b" (gethash "a" mp)))))

(deftest reader-schema-adds-default
  (let* ((writer "{\"type\":\"record\",\"name\":\"U\",\"fields\":[{\"name\":\"id\",\"type\":\"int\"}]}")
         (reader "{\"type\":\"record\",\"name\":\"U\",\"fields\":[{\"name\":\"id\",\"type\":\"int\"},{\"name\":\"nick\",\"type\":\"string\",\"default\":\"x\"}]}")
         (back (decode (encode (%ht "id" 3) :schema writer)
                       :schema writer :reader-schema reader)))
    (ok (= 3 (gethash "id" back)))
    (ok (string= "x" (gethash "nick" back)))))

(defun %octets (&rest bytes)
  (coerce bytes '(vector (unsigned-byte 8))))

(defparameter *union2*
  "[{\"type\":\"record\",\"name\":\"A\",\"fields\":[{\"name\":\"x\",\"type\":\"int\"}]},{\"type\":\"record\",\"name\":\"B\",\"fields\":[{\"name\":\"y\",\"type\":\"string\"}]}]")

;;; #11: a union's branch is matched by name, not by kind.
(deftest union-two-records
  (let ((b (decode (%octets 2 4 #x68 #x69) :schema *union2*))
        (a (decode (%octets 0 #x0e) :schema *union2*)))
    (ok (equal "hi" (gethash "y" b)))
    (ok (= 1 (hash-table-count b)))
    (ok (= 7 (gethash "x" a))))
  (let* ((reader "[{\"type\":\"record\",\"name\":\"B\",\"fields\":[{\"name\":\"y\",\"type\":\"string\"},{\"name\":\"z\",\"type\":\"int\",\"default\":5}]},{\"type\":\"record\",\"name\":\"A\",\"fields\":[{\"name\":\"x\",\"type\":\"long\"}]}]")
         (b (decode (%octets 2 4 #x68 #x69) :schema *union2* :reader-schema reader)))
    (ok (equal "hi" (gethash "y" b)))
    (ok (eql 5 (gethash "z" b))))
  (ok (equalp (%octets 2 4 #x68 #x69) (encode (%ht "y" "hi") :schema *union2*))))

;;; #12: a present false / zero / empty value is written, not the default.
(deftest record-false-values-keep
  (let ((schema "{\"type\":\"record\",\"name\":\"Z\",\"fields\":[{\"name\":\"active\",\"type\":\"boolean\",\"default\":true},{\"name\":\"n\",\"type\":\"int\",\"default\":4},{\"name\":\"s\",\"type\":\"string\",\"default\":\"d\"},{\"name\":\"l\",\"type\":{\"type\":\"array\",\"items\":\"int\"},\"default\":[1]}]}"))
    (dolist (value (list '(:active nil :n 0 :s "" :l #())
                         (%ht "active" nil "n" 0 "s" "" "l" #())
                         '(("active") ("n" . 0) ("s" . "") ("l" . #()))))
      (let ((back (decode (encode value :schema schema) :schema schema)))
        (ok (eq nil (gethash "active" back)))
        (ok (eql 0 (gethash "n" back)))
        (ok (equal "" (gethash "s" back)))
        (ok (equalp #() (gethash "l" back)))))
    (let ((back (decode (encode '(:n 0) :schema schema) :schema schema)))
      (ok (eq t (gethash "active" back)))
      (ok (equal "d" (gethash "s" back))))))

;;; #13: range checks on encode, index / length checks and the spec's
;;; resolution rules on decode.
(deftest out-of-range-values
  (ok (signals (encode (expt 2 64) :schema "\"long\"") 'avro-encode-error))
  (ok (signals (encode (expt 2 63) :schema "\"long\"") 'avro-encode-error))
  (ok (signals (encode (expt 2 40) :schema "\"int\"") 'avro-encode-error))
  (ok (signals (encode (expt 2 31) :schema "\"int\"") 'avro-encode-error))
  (ok (signals (encode "x" :schema "\"int\"") 'avro-encode-error))
  (ok (signals (decode (%octets 14) :schema "{\"type\":\"enum\",\"name\":\"E\",\"symbols\":[\"A\",\"B\"]}")
               'avro-decode-error))
  (ok (signals (decode (%octets 1) :schema "\"bytes\"") 'avro-decode-error))
  (ok (signals (decode (%octets 1) :schema "\"string\"") 'avro-decode-error))
  (ok (signals (decode (%octets #xff #xff #xff #xff #xff #xff #xff #xff #xff #x7f) :schema "\"long\"")
               'avro-decode-error))
  (ok (signals (decode (%octets #x80 #x80 #x80 #x80 #x10) :schema "\"int\"") 'avro-decode-error))
  (ok (= (1- (expt 2 63))
         (decode (encode (1- (expt 2 63)) :schema "\"long\"") :schema "\"long\"")))
  (ok (= (- (expt 2 63))
         (decode (encode (- (expt 2 63)) :schema "\"long\"") :schema "\"long\""))))

(deftest resolution-rules
  (let ((ra "{\"type\":\"record\",\"name\":\"R\",\"fields\":[{\"name\":\"a\",\"type\":\"int\"}]}"))
    (ok (signals (decode (encode "abc" :schema "\"string\"") :schema "\"string\"" :reader-schema "\"int\"")
                 'avro-decode-error))
    (ok (signals (decode (encode 5 :schema "\"long\"") :schema "\"long\"" :reader-schema "\"int\"")
                 'avro-decode-error))
    (ok (signals (decode (encode '(:a 1) :schema ra) :schema ra
                                                     :reader-schema "{\"type\":\"record\",\"name\":\"R\",\"fields\":[{\"name\":\"b\",\"type\":\"int\"}]}")
                 'avro-decode-error))
    (let ((back (decode (encode '(:a 1) :schema ra) :schema ra
                                                    :reader-schema "{\"type\":\"record\",\"name\":\"R\",\"fields\":[{\"name\":\"b\",\"type\":\"int\",\"aliases\":[\"a\"]}]}")))
      (ok (eql 1 (gethash "b" back)))
      (ok (= 1 (hash-table-count back))))
    (ok (signals (decode (encode '(:a 1) :schema ra) :schema ra
                                                     :reader-schema "{\"type\":\"record\",\"name\":\"Q\",\"fields\":[{\"name\":\"a\",\"type\":\"int\"}]}")
                 'avro-decode-error))
    (ok (signals (decode (%octets 2) :schema "{\"type\":\"enum\",\"name\":\"E\",\"symbols\":[\"A\",\"B\"]}"
                                     :reader-schema "{\"type\":\"enum\",\"name\":\"E\",\"symbols\":[\"A\"]}")
                 'avro-decode-error))
    (ok (eql 5.0d0 (decode (encode 5 :schema "\"int\"") :schema "\"int\"" :reader-schema "\"double\"")))))

(defun %bytes-consed (thunk)
  #+sbcl (let ((start (sb-ext:get-bytes-consed)))
           (handler-case (funcall thunk) (avro-error () nil))
           (- (sb-ext:get-bytes-consed) start))
  #-sbcl (progn (handler-case (funcall thunk) (avro-error () nil)) 0))

;;; #14: a block count is checked against the input before items are read.
(deftest block-count-bounded
  (flet ((check (octets schema)
           (ok (signals (decode octets :schema schema) 'avro-decode-error))
           (ok (< (%bytes-consed (lambda () (decode octets :schema schema))) (* 1024 1024)))))
    (check (%octets #x80 #x80 #x80 #x10 0) "{\"type\":\"array\",\"items\":\"null\"}")
    (check (%octets #xfe #xff #xff #xff #xff #xff #xff #xff #x7f 0)
           "{\"type\":\"array\",\"items\":\"null\"}")
    (check (%octets #x80 #x80 #x80 #x10 0)
           "{\"type\":\"array\",\"items\":{\"type\":\"record\",\"name\":\"E\",\"fields\":[]}}")
    (check (%octets #x80 #x80 #x80 #x10 0)
           "{\"type\":\"array\",\"items\":{\"type\":\"fixed\",\"name\":\"F0\",\"size\":0}}")
    (check (%octets #x80 #x80 #x80 #x10 0) "{\"type\":\"array\",\"items\":\"int\"}")
    (check (%octets #x80 #x80 #x80 #x10 0) "{\"type\":\"map\",\"values\":\"null\"}"))
  (let ((*avro-max-zero-size-items* 3))
    (ok (signals (decode (%octets 8 0) :schema "{\"type\":\"array\",\"items\":\"null\"}")
                 'avro-decode-error))
    (ok (= 3 (length (decode (%octets 6 0) :schema "{\"type\":\"array\",\"items\":\"null\"}"))))))

;;; #15: nesting past *avro-max-depth* is a decode error, not stack exhaustion.
(deftest nesting-limit
  (let ((schema "{\"type\":\"record\",\"name\":\"L\",\"fields\":[{\"name\":\"next\",\"type\":[\"null\",\"L\"]}]}")
        (deep (make-array 200001 :element-type '(unsigned-byte 8) :initial-element 2)))
    (setf (aref deep 200000) 0)
    (ok (signals (decode deep :schema schema) 'avro-decode-error))
    (ok (hash-table-p (decode (%octets 2 2 0) :schema schema)))
    (let ((*avro-max-depth* 1))
      (ok (signals (decode (%octets 2 2 0) :schema schema) 'avro-decode-error)))))

;;; #18: IEEE bits, little-endian, on every implementation.
(deftest-parametrize float-bytes
    ((type bits)
     :rows '(("float" #x3fc00000) ("float" #x80000000) ("float" 1) ("float" #x7f7fffff)
             ("float" #x7f800000) ("float" #xff800000) ("float" #x7fc00000)
             ("float" #xffc12345) ("float" #x7f800001)
             ("double" #x3ff8000000000000) ("double" #x8000000000000000) ("double" 1)
             ("double" #x7fefffffffffffff) ("double" #x7ff0000000000000)
             ("double" #xfff0000000000000) ("double" #x7ff8000000000000)
             ("double" #xfff8000012345678) ("double" #x7ff0000000000001)))
  (let* ((size (if (string= type "float") 32 64))
         (schema (format nil "~S" type))
         (octets (binary-protocol:pack-integer bits (/ size 8) :endian :little))
         (value (decode octets :schema schema)))
    (ok (typep value (if (= size 32) 'single-float 'double-float)))
    (ok (= bits (binary-protocol:float-bits value size)) "the value")
    (ok (equalp octets (encode value :schema schema)) "the bytes again")))

(deftest float-of-other-reals
  (flet ((bits (value type size)
           (binary-protocol:unpack-integer (encode value :schema (format nil "~S" type))
                                           (/ size 8) :endian :little)))
    (ok (= #x3dcccccd (bits 0.1d0 "float" 32)) "a double is rounded to a float")
    (ok (= #x3f000000 (bits 1/2 "float" 32)))
    (ok (= #x3ff0000000000000 (bits 1 "double" 64)))
    (dolist (case (list '(1d39 "float" 32) (list (expt 10 39) "float" 32)
                        (list (expt 10 400) "double" 64)))
      (ok (signals (apply #'bits case) 'avro-encode-error)
          (format nil "~A too large" (second case))))))

;;; #22: UTF-8 on every implementation, past U+FFFF too.
(deftest-parametrize text-bytes
    ((code-points octets)
     ('(#x41) '(#x41))
     ('(#xE9) '(#xC3 #xA9))
     ('(#x20AC) '(#xE2 #x82 #xAC))
     ('(#x10151) '(#xF0 #x90 #x85 #x91))
     ('(#x1F600 #x61 #x10FFFF) '(#xF0 #x9F #x98 #x80 #x61 #xF4 #x8F #xBF #xBF)))
  (let* ((string (format nil "~{~A~}" (mapcar #'encoding-protocol:code-point-string code-points)))
         (text (apply #'%octets octets))
         (written (apply #'%octets (* 2 (length octets)) octets)))
    (dolist (schema '("\"string\"" "\"bytes\""))
      (ok (equalp written (encode-to-octets string :schema schema)) schema))
    (ok (equal string (decode-octets written :schema "\"string\"")))
    (ok (equal string (decode-octets written :schema "\"bytes\"" :reader-schema "\"string\"")))
    (ok (equalp text (decode-octets written :schema "\"string\"" :reader-schema "\"bytes\"")))))

(deftest bad-text
  (ok (signals (decode-octets (%octets 4 #x61 #xFF) :schema "\"string\"") 'avro-decode-error))
  (ok (signals (encode-to-octets (string (code-char #xD800)) :schema "\"string\"")
               'avro-encode-error)
      "half a surrogate pair is no text"))
