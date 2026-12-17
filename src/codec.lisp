(in-package #:avro-protocol)

(defvar *avro-max-depth* 1000
  "Most records, arrays and maps nested in one decoded value; NIL: no limit.
Deeper input signals `avro-decode-error'.")

(defvar *avro-max-zero-size-items* 1000000
  "Most items that take no input bytes (null, an empty record, fixed 0) in one
decode; NIL: no limit. More signals `avro-decode-error'.")

(defun %u8 (n)
  (make-array n :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))

(defun %push (buf byte)
  (vector-push-extend byte buf))

(defun %write-varint (buf n)
  (let ((v (logand n #xffffffffffffffff)))
    (loop
      (let ((b (logand v #x7f)))
        (setf v (ash v -7))
        (if (zerop v)
            (return (%push buf b))
            (%push buf (logior b #x80)))))))

(defun %write-long (buf n)
  (%write-varint buf (logxor (ash n 1) (ash n -63))))

(defun %octet-vector-p (value)
  (and (vectorp value)
       (not (stringp value))
       (let ((et (array-element-type value)))
         (or (equal et '(unsigned-byte 8))
             (and (not (eq et t)) (subtypep et '(unsigned-byte 8)))))))

(defun %key-string (key)
  (etypecase key
    (string key)
    (symbol (string-downcase (symbol-name key)))
    (character (string key))))

(defun %table-ref (table key)
  "KEY's value in TABLE (hash-table, alist or plist) and whether it is there."
  (let ((name (%key-string key)))
    (cond
      ((hash-table-p table)
       (multiple-value-bind (v found) (gethash key table)
         (when found (return-from %table-ref (values v t))))
       (multiple-value-bind (v found) (gethash name table)
         (when found (return-from %table-ref (values v t))))
       (maphash (lambda (k v)
                  (when (and (typep k '(or string symbol character))
                             (string= (%key-string k) name))
                    (return-from %table-ref (values v t))))
                table)
       (values nil nil))
      ((and (listp table) (consp (first table)))
       (let ((cell (or (assoc key table :test #'equal)
                       (assoc name table :test #'string-equal))))
         (if cell (values (cdr cell) t) (values nil nil))))
      ((listp table)
       (loop for (k v) on table by #'cddr
             when (and (symbolp k) (string-equal (symbol-name k) name))
               do (return-from %table-ref (values v t)))
       (values nil nil))
      (t (values nil nil)))))

#+sbcl
(defun %write-float32 (buf value)
  (let ((bits (sb-kernel:single-float-bits (float value 1.0f0))))
    (loop for shift from 0 to 24 by 8
          do (%push buf (ldb (byte 8 shift) (logand bits #xffffffff))))))

#+sbcl
(defun %write-float64 (buf value)
  (let ((hi (sb-kernel:double-float-high-bits (float value 1.0d0)))
        (lo (sb-kernel:double-float-low-bits (float value 1.0d0))))
    (loop for shift from 0 to 24 by 8
          do (%push buf (ldb (byte 8 shift) lo)))
    (loop for shift from 0 to 24 by 8
          do (%push buf (ldb (byte 8 shift) (logand hi #xffffffff))))))

#-sbcl
(defun %write-float32 (buf value)
  (declare (ignore buf value))
  (error 'avro-encode-error :message "Avro float encode requires SBCL in 0.1.0"))

#-sbcl
(defun %write-float64 (buf value)
  (declare (ignore buf value))
  (error 'avro-encode-error :message "Avro double encode requires SBCL in 0.1.0"))

(defun %find-branch (schema value)
  "Index and branch of union SCHEMA that VALUE matches first, or NIL."
  (loop for branch in (avro-schema-branches schema)
        for i from 0
        when (%matches-p branch value)
          do (return (values i branch))))

(defun %union-branch (schema value)
  (multiple-value-bind (i branch) (%find-branch schema value)
    (unless branch
      (error 'avro-encode-error
             :message (format nil "value ~S matches no union branch" (type-of value))))
    (values i branch)))

(defun %matches-p (schema value)
  (ecase (avro-schema-kind schema)
    (:null (eq value :null))
    (:boolean (or (eq value t) (null value)))
    (:int (typep value '(signed-byte 32)))
    (:long (typep value '(signed-byte 64)))
    ((:float :double) (realp value))
    (:bytes (%octet-vector-p value))
    (:string (stringp value))
    (:enum (let ((s (if (symbolp value) (string-downcase (symbol-name value)) value)))
             (and (stringp s) (find s (avro-schema-symbols schema) :test #'string=))))
    (:fixed (and (%octet-vector-p value)
                 (= (length value) (avro-schema-size schema))))
    (:array (and (or (vectorp value) (listp value)) (not (stringp value))))
    (:map (or (hash-table-p value) (and (listp value) (consp (first value)))))
    (:record
     (cond
       ((typep value 'standard-object) t)
       ((or (hash-table-p value) (listp value))
        ;; Each field is there with a matching value, or has a default.
        (every (lambda (f)
                 (multiple-value-bind (v found) (%table-ref value (avro-field-name f))
                   (if found
                       (%matches-p (avro-field-type f) v)
                       (avro-field-default-bound-p f))))
               (avro-schema-fields schema)))))
    (:union (nth-value 1 (%find-branch schema value)))))

(defun %default-octets (string size)
  "Avro spec: a bytes/fixed default is a JSON string whose code points 0-255 are the bytes."
  (unless (stringp string)
    (error 'avro-schema-error :message "bytes/fixed default must be a JSON string"))
  (when (and size (/= size (length string)))
    (error 'avro-schema-error
           :message (format nil "fixed default has ~D bytes, size is ~D" (length string) size)))
  (map '(vector (unsigned-byte 8))
       (lambda (c)
         (let ((code (char-code c)))
           (unless (< code 256)
             (error 'avro-schema-error
                    :message (format nil "bytes default code point U+~4,'0X is past 255" code)))
           code))
       string))

(defun %default-datum (schema json)
  "Lisp datum for JSON, the default of a field typed SCHEMA."
  (ecase (avro-schema-kind schema)
    ((:null :boolean :int :long :string :enum) json)
    (:float (if (realp json) (float json 1.0f0) json))
    (:double (if (realp json) (float json 1.0d0) json))
    (:bytes (%default-octets json nil))
    (:fixed (%default-octets json (avro-schema-size schema)))
    (:array (map 'vector (lambda (v) (%default-datum (avro-schema-items schema) v))
                 (if (listp json) (coerce json 'vector) json)))
    (:map (let ((out (make-hash-table :test #'equal)))
            (when (hash-table-p json)
              (maphash (lambda (k v)
                         (setf (gethash k out) (%default-datum (avro-schema-values schema) v)))
                       json))
            out))
    (:record (let ((out (make-hash-table :test #'equal)))
               (dolist (f (avro-schema-fields schema) out)
                 (multiple-value-bind (v found) (if (hash-table-p json)
                                                    (gethash (avro-field-name f) json)
                                                    (values nil nil))
                   (cond
                     (found (setf (gethash (avro-field-name f) out)
                                  (%default-datum (avro-field-type f) v)))
                     ((avro-field-default-bound-p f)
                      (setf (gethash (avro-field-name f) out) (%field-default f))))))))
    ;; Avro spec: a union default matches the union's first branch.
    (:union (%default-datum (first (avro-schema-branches schema)) json))))

(defun %field-default (field)
  "FIELD's default as a Lisp datum of its type."
  (%default-datum (avro-field-type field) (avro-field-default field)))

(defun encode-with-schema (schema value buf)
  (ecase (avro-schema-kind schema)
    (:null
     (unless (eq value :null)
       (error 'avro-encode-error :message "expected Avro null"))
     buf)
    (:boolean
     (%push buf (if value 1 0)))
    (:int
     (unless (typep value '(signed-byte 32))
       (error 'avro-encode-error
              :message (format nil "~S is not an Avro int (32-bit integer)" value)))
     (%write-long buf value))
    (:long
     (unless (typep value '(signed-byte 64))
       (error 'avro-encode-error
              :message (format nil "~S is not an Avro long (64-bit integer)" value)))
     (%write-long buf value))
    (:float
     (unless (realp value)
       (error 'avro-encode-error :message (format nil "~S is not an Avro float" value)))
     (%write-float32 buf value))
    (:double
     (unless (realp value)
       (error 'avro-encode-error :message (format nil "~S is not an Avro double" value)))
     (%write-float64 buf value))
    (:bytes
     (let ((octets (if (stringp value)
                       (babel:string-to-octets value :encoding :utf-8)
                       value)))
       (%write-long buf (length octets))
       (loop for b across octets do (%push buf b))))
    (:string
     (let ((octets (babel:string-to-octets (if (symbolp value)
                                               (string-downcase (symbol-name value))
                                               value)
                                           :encoding :utf-8)))
       (%write-long buf (length octets))
       (loop for b across octets do (%push buf b))))
    (:enum
     (let* ((s (if (symbolp value) (string-downcase (symbol-name value)) value))
            (idx (position s (avro-schema-symbols schema) :test #'string=)))
       (unless idx
         (error 'avro-encode-error :message (format nil "unknown enum symbol ~S" s)))
       (%write-long buf idx)))
    (:fixed
     (unless (and (%octet-vector-p value) (= (length value) (avro-schema-size schema)))
       (error 'avro-encode-error :message "fixed length mismatch"))
     (loop for b across value do (%push buf b)))
    (:array
     (let ((seq (if (listp value) (coerce value 'vector) value)))
       (when (plusp (length seq))
         (%write-long buf (length seq))
         (loop for item across seq
               do (encode-with-schema (avro-schema-items schema) item buf)))
       (%write-long buf 0)))
    (:map
     (let ((pairs '()))
       (cond
         ((hash-table-p value)
          (maphash (lambda (k v) (push (cons (%key-string k) v) pairs)) value))
         (t
          (dolist (p value)
            (push (cons (%key-string (car p)) (cdr p)) pairs))))
       (when pairs
         (%write-long buf (length pairs))
         (dolist (p (nreverse pairs))
           (encode-with-schema (%make-avro-schema :kind :string) (car p) buf)
           (encode-with-schema (avro-schema-values schema) (cdr p) buf)))
       (%write-long buf 0)))
    (:record
     (dolist (field (avro-schema-fields schema))
       ;; The default only when the key is absent: NIL is also false.
       (multiple-value-bind (v found) (%table-ref value (avro-field-name field))
         (encode-with-schema (avro-field-type field)
                             (if (or found (not (avro-field-default-bound-p field)))
                                 v
                                 (%field-default field))
                             buf))))
    (:union
     (multiple-value-bind (idx branch) (%union-branch schema value)
       (%write-long buf idx)
       (encode-with-schema branch value buf)))))

(defstruct (%reader (:conc-name %r-) (:constructor %make-reader (octets &optional (index 0))))
  octets index)

(defun %need (reader n)
  (unless (<= (+ (%r-index reader) n) (length (%r-octets reader)))
    (error 'avro-decode-error :message "truncated Avro")))

(defun %read-byte (reader)
  (%need reader 1)
  (prog1 (aref (%r-octets reader) (%r-index reader))
    (incf (%r-index reader))))

(defun %read-varint (reader)
  (let ((shift 0)
        (n 0))
    (loop
      (let ((b (%read-byte reader)))
        (setf n (logior n (ash (logand b #x7f) shift)))
        (when (zerop (logand b #x80))
          (when (>= n (ash 1 64))
            (error 'avro-decode-error :message "Avro varint past 64 bits"))
          (return n))
        (incf shift 7)
        (when (> shift 63)
          (error 'avro-decode-error :message "Avro varint too long"))))))

(defun %read-long (reader)
  (let ((n (%read-varint reader)))
    (logxor (ash n -1) (- (logand n 1)))))

(defun %read-length (reader)
  (let ((n (%read-long reader)))
    (when (minusp n)
      (error 'avro-decode-error :message (format nil "negative Avro length ~D" n)))
    n))

(defun %read-bytes (reader n)
  (%need reader n)
  (let ((out (make-array n :element-type '(unsigned-byte 8))))
    (replace out (%r-octets reader) :start2 (%r-index reader))
    (incf (%r-index reader) n)
    out))

#+sbcl
(defun %read-float32 (reader)
  (let ((bits 0))
    (loop for shift from 0 to 24 by 8
          do (setf bits (logior bits (ash (%read-byte reader) shift))))
    (sb-kernel:make-single-float (if (> bits #x7fffffff)
                                     (- bits (ash 1 32))
                                     bits))))

#+sbcl
(defun %read-float64 (reader)
  (let ((lo 0)
        (hi 0))
    (loop for shift from 0 to 24 by 8
          do (setf lo (logior lo (ash (%read-byte reader) shift))))
    (loop for shift from 0 to 24 by 8
          do (setf hi (logior hi (ash (%read-byte reader) shift))))
    (sb-kernel:make-double-float (if (> hi #x7fffffff)
                                     (- hi (ash 1 32))
                                     hi)
                                 lo)))

#-sbcl
(defun %read-float32 (reader)
  (declare (ignore reader))
  (error 'avro-decode-error :message "Avro float decode requires SBCL in 0.1.0"))

#-sbcl
(defun %read-float64 (reader)
  (declare (ignore reader))
  (error 'avro-decode-error :message "Avro double decode requires SBCL in 0.1.0"))

(defun %promote (value writer reader)
  "VALUE written as WRITER, as READER's type (Avro spec promotion table)."
  (let ((wk (avro-schema-kind writer))
        (rk (avro-schema-kind reader)))
    (cond
      ((eq wk rk) value)
      ((and (eq wk :int) (eq rk :long)) value)
      ((and (member wk '(:int :long)) (eq rk :float)) (float value 1.0f0))
      ((and (member wk '(:int :long :float)) (eq rk :double)) (float value 1.0d0))
      ((and (eq wk :string) (eq rk :bytes))
       (babel:string-to-octets value :encoding :utf-8))
      ((and (eq wk :bytes) (eq rk :string))
       (babel:octets-to-string value :encoding :utf-8))
      (t (error 'avro-decode-error
                :message (format nil "Avro ~(~A~) cannot be read as ~(~A~)" wk rk))))))

(defun %promotable-p (wk rk)
  (member rk (case wk
               (:int '(:long :float :double))
               (:long '(:float :double))
               (:float '(:double))
               (:string '(:bytes))
               (:bytes '(:string)))))

(defun %short-name (name)
  (let ((dot (position #\. name :from-end t)))
    (if dot (subseq name (1+ dot)) name)))

(defun %names-match-p (writer reader)
  "Same unqualified name, or WRITER's name among READER's aliases."
  (let ((wn (avro-schema-name writer))
        (rn (avro-schema-name reader)))
    (or (null wn) (null rn)
        (string= (%short-name wn) (%short-name rn))
        (some (lambda (alias)
                (and (stringp alias)
                     (or (equal alias (avro-schema-fullname writer))
                         (string= (%short-name alias) (%short-name wn)))))
              (avro-schema-aliases reader)))))

(defun %schemas-match-p (writer reader)
  "Avro spec: data written as WRITER can be read as READER (unions aside)."
  (let ((wk (avro-schema-kind writer))
        (rk (avro-schema-kind reader)))
    (or (and (eq wk rk)
             (case wk
               ((:record :enum) (%names-match-p writer reader))
               (:fixed (and (%names-match-p writer reader)
                            (eql (avro-schema-size writer) (avro-schema-size reader))))
               (t t)))
        (and (%promotable-p wk rk) t))))

(defun %schema-label (schema)
  (or (avro-schema-fullname schema)
      (string-downcase (symbol-name (avro-schema-kind schema)))))

(defun %reader-branch (writer branches)
  "First of the reader's union BRANCHES that WRITER resolves to: same kind
first, then a promotion."
  (or (find-if (lambda (b)
                 (and (eq (avro-schema-kind b) (avro-schema-kind writer))
                      (%schemas-match-p writer b)))
               branches)
      (find-if (lambda (b) (%schemas-match-p writer b)) branches)
      (error 'avro-decode-error
             :message (format nil "no branch of the reader union matches Avro ~A"
                              (%schema-label writer)))))

(defun %reader-field (wfield rfields)
  "The reader field for writer field WFIELD: by name, then by the reader's aliases."
  (let ((name (avro-field-name wfield)))
    (or (find name rfields :key #'avro-field-name :test #'equal)
        (find-if (lambda (rf) (member name (avro-field-aliases rf) :test #'equal))
                 rfields))))

(defun %min-size (schema &optional seen)
  "Fewest input bytes a value of SCHEMA takes."
  (if (member schema seen :test #'eq)
      0
      (ecase (avro-schema-kind schema)
        (:null 0)
        ((:boolean :int :long :bytes :string :enum :array :map :union) 1)
        (:float 4)
        (:double 8)
        (:fixed (or (avro-schema-size schema) 0))
        (:record (loop for f in (avro-schema-fields schema)
                       sum (%min-size (avro-field-type f) (cons schema seen)))))))

(defun decode-with-schema (writer reader-schema octet-reader)
  "Read a value written as WRITER, resolved to READER-SCHEMA (NIL: WRITER)."
  (let ((zero-size-items 0)
        (min-sizes (make-hash-table :test #'eq)))
    (labels ((fail (control &rest args)
               (error 'avro-decode-error :message (apply #'format nil control args)))
             (min-size (schema)
               (or (gethash schema min-sizes)
                   (setf (gethash schema min-sizes) (%min-size schema))))
             (block-count (rd item-min)
               ;; The next block's item count, checked against the input left
               ;; before any item is read.
               (let ((count (%read-long rd)))
                 (when (minusp count)
                   (setf count (- count))
                   (%read-length rd))
                 (if (plusp item-min)
                     (when (> (* count item-min)
                              (- (length (%r-octets rd)) (%r-index rd)))
                       (fail "Avro block of ~D items runs past the end of the input" count))
                     (when (and *avro-max-zero-size-items*
                                (> (incf zero-size-items count) *avro-max-zero-size-items*))
                       (fail "more than ~D zero-size Avro items (*avro-max-zero-size-items*)"
                             *avro-max-zero-size-items*)))
                 count))
             (deeper (depth)
               (let ((d (1+ depth)))
                 (when (and *avro-max-depth* (> d *avro-max-depth*))
                   (fail "Avro value nested deeper than ~D (*avro-max-depth*)" *avro-max-depth*))
                 d))
             (read-string (rd)
               (babel:octets-to-string (%read-bytes rd (%read-length rd)) :encoding :utf-8))
             (walk (w r rd depth)
               ;; R is W when there is no reader schema for this part.
               (let ((wk (avro-schema-kind w))
                     (rk (avro-schema-kind r)))
                 (cond
                   ((eq wk :union)
                    (let ((idx (%read-long rd))
                          (branches (avro-schema-branches w)))
                      (unless (< -1 idx (length branches))
                        (fail "Avro union index ~D out of range" idx))
                      (let ((wb (nth idx branches)))
                        (walk wb
                              (cond ((eq r w) wb)
                                    ((eq rk :union) (%reader-branch wb (avro-schema-branches r)))
                                    (t r))
                              rd depth))))
                   ((eq rk :union)
                    (walk w (%reader-branch w (avro-schema-branches r)) rd depth))
                   (t
                    (unless (or (eq r w) (%schemas-match-p w r))
                      (fail "Avro ~A cannot be read as ~A" (%schema-label w) (%schema-label r)))
                    (ecase wk
                      (:null :null)
                      (:boolean (plusp (%read-byte rd)))
                      (:int
                       (let ((v (%read-long rd)))
                         (unless (typep v '(signed-byte 32))
                           (fail "Avro int ~D is past 32 bits" v))
                         (%promote v w r)))
                      (:long (%promote (%read-long rd) w r))
                      (:float (%promote (%read-float32 rd) w r))
                      (:double (%promote (%read-float64 rd) w r))
                      (:bytes (%promote (%read-bytes rd (%read-length rd)) w r))
                      (:string (%promote (read-string rd) w r))
                      (:enum
                       (let ((idx (%read-long rd))
                             (symbols (avro-schema-symbols w)))
                         (unless (< -1 idx (length symbols))
                           (fail "Avro enum index ~D out of range for ~A" idx (%schema-label w)))
                         (let ((sym (nth idx symbols)))
                           (cond
                             ((eq r w) sym)
                             ((find sym (avro-schema-symbols r) :test #'equal) sym)
                             ((avro-schema-default r))
                             (t (fail "Avro enum symbol ~A is not in ~A and it has no default"
                                      sym (%schema-label r)))))))
                      (:fixed (%read-bytes rd (avro-schema-size w)))
                      (:array
                       (let* ((d (deeper depth))
                              (item-w (avro-schema-items w))
                              (item-r (if (eq r w) item-w (avro-schema-items r)))
                              (item-min (min-size item-w))
                              (acc (make-array 8 :adjustable t :fill-pointer 0)))
                         (loop for count = (block-count rd item-min)
                               until (zerop count)
                               do (dotimes (i count)
                                    (vector-push-extend (walk item-w item-r rd d) acc)))
                         (coerce acc 'vector)))
                      (:map
                       (let* ((d (deeper depth))
                              (val-w (avro-schema-values w))
                              (val-r (if (eq r w) val-w (avro-schema-values r)))
                              (entry-min (1+ (min-size val-w)))
                              (ht (make-hash-table :test #'equal)))
                         (loop for count = (block-count rd entry-min)
                               until (zerop count)
                               do (dotimes (i count)
                                    (let ((k (read-string rd)))
                                      (setf (gethash k ht) (walk val-w val-r rd d)))))
                         ht))
                      (:record
                       (let ((d (deeper depth))
                             (out (make-hash-table :test #'equal))
                             (rfields (avro-schema-fields r)))
                         (dolist (wf (avro-schema-fields w))
                           (let* ((rf (if (eq r w) wf (%reader-field wf rfields)))
                                  (wt (avro-field-type wf))
                                  (v (walk wt (if rf (avro-field-type rf) wt) rd d)))
                             (when rf
                               (setf (gethash (avro-field-name rf) out) v))))
                         (unless (eq r w)
                           (dolist (rf rfields)
                             (unless (nth-value 1 (gethash (avro-field-name rf) out))
                               (if (avro-field-default-bound-p rf)
                                   (setf (gethash (avro-field-name rf) out) (%field-default rf))
                                   (fail "Avro reader field ~A of ~A has no value and no default"
                                         (avro-field-name rf) (%schema-label r))))))
                         out))))))))
      (walk writer (or reader-schema writer) octet-reader 0))))

(defun encode-avro (schema value)
  (let ((buf (%u8 64)))
    (encode-with-schema (parse-schema schema) value buf)
    (coerce buf '(simple-array (unsigned-byte 8) (*)))))

(defun decode-avro (schema octets &optional reader-schema)
  (let ((rd (%make-reader octets))
        (writer (parse-schema schema))
        (rsch (and reader-schema (parse-schema reader-schema))))
    (prog1 (decode-with-schema writer rsch rd)
      (unless (= (%r-index rd) (length octets))
        (error 'avro-decode-error :message "trailing Avro bytes")))))
