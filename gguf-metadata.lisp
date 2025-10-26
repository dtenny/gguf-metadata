(in-package :gguf-metadata)

;;;; GGUF binary parsing utilities

(defun read-bytes (stream n)
  (let ((buf (make-array n :element-type '(unsigned-byte 8))))
    (read-sequence buf stream)
    buf))

(defun bytes-to-int (bytes &key (signed nil))
  (let ((val 0))
    (loop for b across bytes
          for i from 0
          do (setf val (+ val (ash b (* 8 i)))))
    (if (and signed
             (> (length bytes) 0)
             (>= (aref bytes (1- (length bytes)))
                 128)) ; sign bit
        (- val (ash 1 (* 8 (length bytes))))
        val)))

(defun read-uint8  (s) (bytes-to-int (read-bytes s 1)))
(defun read-int8   (s) (bytes-to-int (read-bytes s 1) :signed t))
(defun read-uint16 (s) (bytes-to-int (read-bytes s 2)))
(defun read-int16  (s) (bytes-to-int (read-bytes s 2) :signed t))
(defun read-uint32 (s) (bytes-to-int (read-bytes s 4)))
(defun read-int32  (s) (bytes-to-int (read-bytes s 4) :signed t))
(defun read-uint64 (s) (bytes-to-int (read-bytes s 8)))
(defun read-int64  (s) (bytes-to-int (read-bytes s 8) :signed t))

(defun read-float32 (s)
  (let ((bytes (read-bytes s 4)))
    (coerce
     (let ((bits (bytes-to-int bytes)))
       (let* ((sign (if (zerop (logand bits #x80000000)) 1.0 -1.0))
              (exp  (logand (ash bits -23) #xFF))
              (mant (logand bits #x7FFFFF)))
         (if (zerop exp)
             (* sign (expt 2 -126) (/ mant (expt 2 23)))
             (* sign (expt 2 (- exp 127))
                (1+ (/ mant (expt 2 23)))))))
     'single-float)))

(defun read-float64 (s)
  (let ((bytes (read-bytes s 8)))
    (coerce
     (let ((bits (bytes-to-int bytes)))
       (let* ((sign (if (zerop (logand bits #x8000000000000000)) 1.0d0 -1.0d0))
              (exp  (logand (ash bits -52) #x7FF))
              (mant (logand bits #xFFFFFFFFFFFFF)))
         (if (zerop exp)
             (* sign (expt 2 -1022) (/ mant (expt 2 52)))
             (* sign (expt 2 (- exp 1023))
                (1+ (/ mant (expt 2 52)))))))
     'double-float)))

(defun read-string (stream length)
  (let ((bytes (read-bytes stream length)))
    (map 'string #'code-char bytes)))

;;;; Value reader (handles recursion for arrays)

(defun read-gguf-value (stream type)
  (case type
    (0 (read-uint8 stream))
    (1 (read-int8 stream))
    (2 (read-uint16 stream))
    (3 (read-int16 stream))
    (4 (read-uint32 stream))
    (5 (read-int32 stream))
    (6 (read-float32 stream))
    (7 (not (zerop (read-uint8 stream)))) ; BOOL
    (8 (let ((len (read-uint64 stream)))
         (read-string stream len)))
    (9 (let* ((subtype (read-uint32 stream))
              (len (read-uint64 stream)))
         (loop repeat len collect (read-gguf-value stream subtype))))
    (10 (read-uint64 stream))
    (11 (read-int64 stream))
    (12 (read-float64 stream))
    (t (format nil "<unknown type ~A>" type))))

(defun majority-tensor-type (file-type)
  "Decode the value of general.file-type, which is an enumerated
value describing the type of the majority of tensors in the file."
  (case file-type
    (0 "ALL_F32")
    (1 "MOSTLY_F16")
    (2 "MOSTLY_Q4_0")
    (3 "MOSTLY_Q4_1")
    (4 "MOSTLY_Q4_1_SOME_F16")
    (5 "MOSTLY_Q4_2 (support removed)")
    (6 "MOSTLY_Q4_3 (support removed)")
    (7 "MOSTLY_Q8_0")
    (8 "MOSTLY_Q5_0")
    (9 "MOSTLY_Q5_1")
    (10 "MOSTLY_Q2_K")
    (11 "MOSTLY_Q3_K_S")
    (12 "MOSTLY_Q3_K_M")
    (13 "MOSTLY_Q3_K_L")
    (14 "MOSTLY_Q4_K_S")
    (15 "MOSTLY_Q4_K_M")
    (16 "MOSTLY_Q5_K_S")
    (17 "MOSTLY_Q5_K_M")
    (18 "MOSTLY_Q6_K")
    (t (format nil "unknown general.file_type ~s" file-type))))

(defun read-gguf-metadata (pathname)
  "Reads full metadata from a GGUF model file and returns a hash table of key → value.
Keys are strings, with :test 'equal.

The count of the number of hashtable keys is identical to the count of keys
in the GGUF file, we don't add any additional keys though we do return
some additional values read from the file.

The following values are returned:
- the hash-table with the gguf metadata
- the GGUF version of the file data (should be V3+)
- the number of tensors in the model file.

TBD:Some of the values are fairly large, unclear if we want options to filter
out things like tokenizer.* keys from even entering the hash table."
  (with-open-file (s pathname :direction :input :element-type '(unsigned-byte 8))
    (let* ((magic (read-string s 4))
           (version (read-uint32 s))
           (tensor-count (read-uint64 s))
           (kv-count (read-uint64 s))
           (table (make-hash-table :test 'equal :size kv-count)))
      (unless (string= magic "GGUF")
        (error "Not a GGUF file: magic was ~S" magic))
      (dotimes (i kv-count)
        (let* ((key-len (read-uint64 s))
               (key (read-string s key-len))
               (val-type (read-uint32 s))
               (value (read-gguf-value s val-type)))
          (setf (gethash key table) value)))
      (values table version tensor-count))))

(defun report-gguf-metadata (pathname)
  "Reads GGUF metadata and prints key model info. 

The following values are returned:
- the hash-table with the gguf metadata
- the GGUF version of the file data (should be V3+)
- the number of tensors in the model file."

  ;; We can just about synthezise what we see from filename, e.g. phi-2.q4_k_m
  ;; <general.name>-<general.quantization_version>.<majority-tensor-type>
  ;; if we strip out the "MOSTLY_" prefix.  Though in the case of phy
  ;; that would yield phi2-2, oops.

  (multiple-value-bind (meta gguf-version tensor-count)
      (read-gguf-metadata pathname)
    (format t "~&GGUF version ~D, ~D tensors, ~D metadata entries~%"
            gguf-version tensor-count (hash-table-count meta))
    (format t "~&Model name: ~A~%"
            (gethash "general.name" meta "unknown"))
    (format t "Model version: ~A~%"
            (gethash "general.version" meta "unknown"))
    (format t "Architecture: ~A~%"
            (gethash "general.architecture" meta "unknown"))
    (format t "Quantization: ~A~%"
            (majority-tensor-type (gethash "general.file_type" meta)))
    (format t "Size label: ~a~%" 
            (gethash "general.size_label" meta "unknown"))
    (format t "Quantization version: ~A~%"
            (gethash "general.quantization_version" meta "unknown"))
    ;; <general.architecture>.context_length
    (let ((name (gethash "general.architecture" meta)))
      (when name
        (format t "~a.context_length: ~s~%" 
                name
                (gethash (format nil "~a.context_length" name) meta "unknown"))))
   (values meta gguf-version tensor-count)))

#|
(progn ;requires alexandria in your packages
(let ((ht (gguf-metadata:report-gguf-metadata "~/models/Mistral-7B-Instruct-v0.3.Q5_K_M.gguf")))
  (format t "~%Keys: ~s~%" (sort (alexandria:hash-table-keys ht) #'string<)))
(let ((ht (gguf-metadata:report-gguf-metadata "~/models/mistral-7b-instruct-v0.2.Q4_K_M.gguf")))
  (format t "~%Keys: ~s~%" (sort (alexandria:hash-table-keys ht) #'string<)))
(let ((ht (gguf-metadata:report-gguf-metadata "~/models/phi-2.q4_k_m.gguf")))
  (format t "~%Keys: ~s~%" (sort (alexandria:hash-table-keys ht) #'string<)))
)
|#
