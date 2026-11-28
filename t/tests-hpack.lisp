(in-package #:hpack-codec/test)

(defun header-pairs (headers)
  (mapcar (lambda (header)
            (list (hpack-header-name header)
                  (hpack-header-value header)))
          headers))
(defun check-decoder-size-setting (size)
  (let ((decoder (make-hpack-decoder :maximum-table-size (+ size 34)))
        (update (hpack-encode-integer (1+ size) 5 32)))
    (hpack-decode-header-block decoder (octets 64 1 97 1 98))
    (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 1)
    (expect (eq (hpack-decoder-set-table-size decoder size) decoder) :to-equalp t)
    (expect (hpack-decoder-maximum-table-size decoder) :to-equalp size)
    (expect (hpack-table-maximum-size (hpack-decoder-table decoder)) :to-equalp size)
    (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp (if (< size 34) 0 1))
    (signals hpack-decoding-error (hpack-decode-header-block decoder update))
    (expect (hpack-table-maximum-size (hpack-decoder-table decoder)) :to-equalp size)
    (hpack-decoder-set-table-size decoder (1+ size))
    (expect (hpack-decode-header-block decoder update) :to-equalp nil)
    (expect (hpack-decoder-maximum-table-size decoder) :to-equalp (1+ size))
    (expect (hpack-table-maximum-size (hpack-decoder-table decoder)) :to-equalp (1+ size))))
(defun check-static-encoding (value)
  (let* ((size (length value))
         (static (make-hpack-header :name ":method" :value "GET"))
         (literal (make-hpack-header :name "x" :value value :representation :incremental-indexing))
         (headers (list static literal))
         (block (hpack-encode-static-header-block headers :huffman nil))
         (decoder (make-hpack-decoder))
         (decoded (hpack-decode-header-block decoder block))
         (header-bytes (+ 75 size))
         (string-size (max 1 size)))
    (progn (expect block :to-equalp (concatenate (quote (vector (unsigned-byte 8))) (octets 130 0 1 120) (if (< size 127) (octets size) (octets 127 (- size 127))) (ascii value))) (expect (hpack-encode-static-header-block headers :huffman nil) :to-equalp block))
    (expect (header-pairs decoded) :to-equalp (list (list (ascii ":method") (ascii "GET")) (list (ascii "x") (ascii value))))
    (expect (mapcar (function hpack-header-representation) decoded) :to-equalp (quote (:indexed :without-indexing)))
    (expect (hpack-header-representation static) :to-equalp :auto)
    (expect (hpack-header-representation literal) :to-equalp :incremental-indexing)
    (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0)
    (let* ((sensitive (make-hpack-header :name ":method" :value "GET" :representation :indexed))
           (sensitive-block (hpack-encode-static-header-block (list sensitive) :huffman nil :sensitive-predicate (lambda (name value) (declare (ignore name value)) t)))
           (result (first (hpack-decode-header-block decoder sensitive-block))))
      (expect sensitive-block :to-equalp (octets 18 3 71 69 84))
      (expect (hpack-header-representation result) :to-equalp :never-indexed)
      (expect (hpack-header-representation sensitive) :to-equalp :indexed)
      (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0))
    (signals hpack-limit-error (hpack-encode-static-header-block headers :huffman nil :maximum-field-count 1))
    (signals hpack-limit-error (hpack-encode-static-header-block headers :huffman nil :maximum-header-list-size (1- header-bytes)))
    (signals hpack-limit-error (hpack-encode-static-header-block headers :huffman nil :maximum-string-length (1- string-size)))
    (signals hpack-limit-error (hpack-encode-static-header-block headers :huffman nil :maximum-block-size (1- (length block))))
    (expect (hpack-encode-static-header-block headers :huffman nil :maximum-field-count 2 :maximum-header-list-size header-bytes :maximum-string-length string-size :maximum-block-size (length block)) :to-equalp block)))
(defun check-size-update (size)
  (let ((encoder (make-hpack-encoder :huffman nil))
        (decoder (make-hpack-decoder)))
    (hpack-decode-header-block decoder (hpack-encode-header-block encoder (list (cons "a" "b"))))
    (expect (hpack-table-count (hpack-encoder-table encoder)) :to-equalp 1)
    (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 1)
    (hpack-encoder-set-table-size encoder 0)
    (hpack-encoder-set-table-size encoder size)
    (let* ((rest (- size 31))
           (final (cond ((< size 31) (octets (+ 32 size)))
                        ((< rest 128) (octets 63 rest))
                        (t (octets 63 (+ 128 (mod rest 128)) (floor rest 128)))))
           (expected (if (zerop size) (octets 32) (concatenate (quote (vector (unsigned-byte 8))) (octets 32) final)))
           (block (hpack-encode-header-block encoder nil)))
      (expect block :to-equalp expected)
      (expect (hpack-decode-header-block decoder block) :to-equalp nil)
      (expect (hpack-table-maximum-size (hpack-decoder-table decoder)) :to-equalp size)
      (expect (hpack-table-maximum-size (hpack-encoder-table encoder)) :to-equalp size)
      (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0)
      (expect (hpack-table-count (hpack-encoder-table encoder)) :to-equalp 0))))
(defun check-table-copy (n)
  (let ((source (make-hpack-table))
        (target (make-hpack-table))
        (name (make-array n :element-type (quote (unsigned-byte 8)) :initial-element 120)))
    (hpack-table-insert source name (octets 121))
    (let ((entry (hpack-table-lookup source 62)))
      (hpack-table-insert target entry)
      (expect (hpack-table-entry-name (hpack-table-lookup target 62)) :to-equalp name)
      (signals hpack-codec-error (hpack-table-insert target entry nil)))))
(defun check-table-eviction (n)
  (let* ((name (make-array n :element-type (quote (unsigned-byte 8)) :initial-element 120))
         (value (octets 1))
         (size (+ 33 n)))
    (loop for limit from (1- size) to (* 2 size)
          for table = (make-hpack-table :maximum-size limit)
          do (hpack-table-insert table name value)
          (if (< limit size)
              (progn
                (expect (hpack-table-count table) :to-equalp 0)
                (expect (hpack-table-size table) :to-equalp 0))
            (progn
              (expect (hpack-table-size table) :to-equalp size)
              (expect (hpack-table-find-exact table name value) :to-equalp 62)
              (hpack-table-insert table name (octets 2))
              (expect (hpack-table-size table) :to-equalp
                      (if (< limit (* 2 size)) size (* 2 size)))
              (expect (hpack-table-count table) :to-equalp
                      (if (< limit (* 2 size)) 1 2))
              (expect (hpack-table-find-name table name) :to-equalp 62)
              (expect (hpack-table-entry-value (hpack-table-lookup table 62))
                      :to-equalp (octets 2))
              (when (>= limit (* 2 size))
                (expect (hpack-table-find-exact table name value) :to-equalp 63)))))))

(describe "HPACK static and dynamic tables"
  (it "exposes the RFC static table and protects every entry"
    (expect (hpack-static-table-count) :to-equalp 61)
    (expect (hpack-table-entry-name (hpack-static-table-entry 2)) :to-equalp (ascii ":method"))
    (expect (hpack-table-entry-value (hpack-static-table-entry 2)) :to-equalp (ascii "GET"))
    (loop for index from 1 to (hpack-static-table-count)
          for entry = (hpack-static-table-entry index)
          for name = (copy-seq (hpack-table-entry-name entry))
          for value = (copy-seq (hpack-table-entry-value entry))
          do (when (plusp (length name)) (setf (aref (hpack-table-entry-name entry) 0) 0))
             (when (plusp (length value)) (setf (aref (hpack-table-entry-value entry) 0) 0))
             (expect (hpack-table-entry-name (hpack-static-table-entry index)) :to-equalp name)
             (expect (hpack-table-entry-value (hpack-static-table-entry index)) :to-equalp value)))
  (cl-weave:it-property "keeps entries within the size limit and evicts oldest first"
      ((n (cl-weave:gen-integer :min 0 :max 128)))
    (check-table-eviction n))
  (it "keeps entries within the size limit and evicts oldest first at fixed boundaries"
    (check-table-eviction 128))
  (cl-weave:it-property "copies entries and rejects an extra value"
      ((n (cl-weave:gen-integer :min 0 :max 128)))
    (check-table-copy n))
  (it "copies entries and rejects an extra value at fixed boundaries"
    (check-table-copy 128)))

(describe "HPACK string literals"
  (cl-weave:it-property "round trips arbitrary octets as raw and Huffman literals"
      ;; 257 choices avoid fixing parity in the generator.
      ((values (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 256)
                                  :min-length 0 :max-length 128)))
    (let ((input (map (quote (vector (unsigned-byte 8)))
                      (lambda (value) (mod value 256)) values)))
      (dolist (huffman (quote (nil t)))
        (let ((encoded (hpack-encode-string input :huffman huffman)))
          (multiple-value-bind (decoded position encoded-huffman)
              (hpack-read-string encoded 0)
            (expect decoded :to-equalp input)
            (expect position :to-equalp (length encoded))
            (expect encoded-huffman :to-equalp huffman)))
        (when huffman
          (let* ((encoded (hpack-huffman-encode input))
                 (end (1+ (length encoded)))
                 (wrapped (make-array (1+ end) :element-type (quote (unsigned-byte 8))
                                              :initial-element 255)))
            (setf (aref wrapped end) 0)
            (replace wrapped encoded :start1 1)
            (expect (hpack-codec::%hpack-huffman-decode-range wrapped 1 end nil)
                    :to-equalp input))))))
  (cl-weave:it-property "rejects truncated or over-limit raw literals"
      ;; 257 choices avoid fixing parity in the generator.
      ((values (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 256) :min-length 1 :max-length 127)))
    (let* ((input (map (quote (vector (unsigned-byte 8)))
                       (lambda (value) (mod value 256)) values))
           (encoded (hpack-encode-string input :huffman nil)))
      (expect (hpack-read-string encoded 0 :maximum-length (length input)) :to-equalp input)
      (signals hpack-decoding-error
        (hpack-read-string (subseq encoded 0 (1- (length encoded))) 0))
      (signals hpack-limit-error
        (hpack-read-string encoded 0 :maximum-length (1- (length input)))))))

(describe "HPACK RFC 7541 request examples"
  (it "matches the raw and Huffman request sequences"
    (let ((first (list (cons ":method" "GET") (cons ":scheme" "http") (cons ":path" "/") (cons ":authority" "www.example.com")))
          (raw-second (list (cons ":method" "GET") (cons ":scheme" "http") (cons ":path" "/") (cons ":authority" "www.example.com") (cons "cache-control" "no-cache")))
          (huffman-second (list (cons ":method" "GET") (cons ":scheme" "http") (cons ":path" "/index.html") (cons ":authority" "www.example.com") (cons "cache-control" "no-cache")))
          (third (list (cons ":method" "GET") (cons ":scheme" "https") (cons ":path" "/index.html") (cons ":authority" "www.example.com") (cons "custom-key" "custom-value"))))
      (dolist (huffman (quote (nil t :alternate)))
        (let ((encoder (make-hpack-encoder :huffman (not (null huffman))))
              (decoder (make-hpack-decoder))
              (headers (list first (if (eq huffman :alternate) huffman-second raw-second) third))
              (blocks (if huffman
                          (list (octets #x82 #x86 #x84 #x41 #x8c #xf1 #xe3 #xc2 #xe5 #xf2 #x3a #x6b #xa0 #xab #x90 #xf4 #xff)
                                (if (eq huffman :alternate) (octets #x82 #x86 #x85 #xbe #x58 #x86 #xa8 #xeb #x10 #x64 #x9c #xbf) (octets #x82 #x86 #x84 #xbe #x58 #x86 #xa8 #xeb #x10 #x64 #x9c #xbf))
                                (octets #x82 #x87 #x85 #xbf #x40 #x88 #x25 #xa8 #x49 #xe9 #x5b #xa9 #x7d #x7f #x89 #x25 #xa8 #x49 #xe9 #x5b #xb8 #xe8 #xb4 #xbf))
                          (list (octets #x82 #x86 #x84 #x41 #x0f #x77 #x77 #x77 #x2e #x65 #x78 #x61 #x6d #x70 #x6c #x65 #x2e #x63 #x6f #x6d)
                                (octets #x82 #x86 #x84 #xbe #x58 #x08 #x6e #x6f #x2d #x63 #x61 #x63 #x68 #x65)
                                (octets #x82 #x87 #x85 #xbf #x40 #x0a #x63 #x75 #x73 #x74 #x6f #x6d #x2d #x6b #x65 #x79 #x0c #x63 #x75 #x73 #x74 #x6f #x6d #x2d #x76 #x61 #x6c #x75 #x65)))))
          (loop for fields in headers for expected in blocks
                do (expect (hpack-encode-header-block encoder fields) :to-equalp expected)
                   (expect (header-pairs (hpack-decode-header-block decoder expected))
                           :to-equalp (mapcar (lambda (field) (list (ascii (car field)) (ascii (cdr field)))) fields))))))))

(describe "HPACK RFC 7541 response examples"
  (it "matches the raw and Huffman response example sequences"
    (let* ((header-lists
             (list
              (list (cons ":status" "302")
                    (cons "cache-control" "private")
                    (cons "date" "Mon, 21 Oct 2013 20:13:21 GMT")
                    (cons "location" "https://www.example.com"))
              (list (cons ":status" "307")
                    (cons "cache-control" "private")
                    (cons "date" "Mon, 21 Oct 2013 20:13:21 GMT")
                    (cons "location" "https://www.example.com"))
              (list (cons ":status" "200")
                    (cons "cache-control" "private")
                    (cons "date" "Mon, 21 Oct 2013 20:13:22 GMT")
                    (cons "location" "https://www.example.com")
                    (cons "content-encoding" "gzip")
                    (cons "set-cookie"
                          "foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; max-age=3600; version=1"))))
           (raw-blocks
             (list
              (octets #x48 #x03 #x33 #x30 #x32 #x58 #x07 #x70 #x72 #x69
                      #x76 #x61 #x74 #x65 #x61 #x1d #x4d #x6f #x6e #x2c
                      #x20 #x32 #x31 #x20 #x4f #x63 #x74 #x20 #x32 #x30
                      #x31 #x33 #x20 #x32 #x30 #x3a #x31 #x33 #x3a #x32
                      #x31 #x20 #x47 #x4d #x54 #x6e #x17 #x68 #x74 #x74
                      #x70 #x73 #x3a #x2f #x2f #x77 #x77 #x77 #x2e #x65
                      #x78 #x61 #x6d #x70 #x6c #x65 #x2e #x63 #x6f #x6d)
              (octets #x48 #x03 #x33 #x30 #x37 #xc1 #xc0 #xbf)
              (octets #x88 #xc1 #x61 #x1d #x4d #x6f #x6e #x2c #x20 #x32
                      #x31 #x20 #x4f #x63 #x74 #x20 #x32 #x30 #x31 #x33
                      #x20 #x32 #x30 #x3a #x31 #x33 #x3a #x32 #x32 #x20
                      #x47 #x4d #x54 #xc0 #x5a #x04 #x67 #x7a #x69 #x70
                      #x77 #x38 #x66 #x6f #x6f #x3d #x41 #x53 #x44 #x4a
                      #x4b #x48 #x51 #x4b #x42 #x5a #x58 #x4f #x51 #x57
                      #x45 #x4f #x50 #x49 #x55 #x41 #x58 #x51 #x57 #x45
                      #x4f #x49 #x55 #x3b #x20 #x6d #x61 #x78 #x2d #x61
                      #x67 #x65 #x3d #x33 #x36 #x30 #x30 #x3b #x20 #x76
                      #x65 #x72 #x73 #x69 #x6f #x6e #x3d #x31)))
           (huffman-blocks
             (list
              (octets #x48 #x82 #x64 #x02 #x58 #x85 #xae #xc3 #x77 #x1a
                      #x4b #x61 #x96 #xd0 #x7a #xbe #x94 #x10 #x54 #xd4
                      #x44 #xa8 #x20 #x05 #x95 #x04 #x0b #x81 #x66 #xe0
                      #x82 #xa6 #x2d #x1b #xff #x6e #x91 #x9d #x29 #xad
                      #x17 #x18 #x63 #xc7 #x8f #x0b #x97 #xc8 #xe9 #xae
                      #x82 #xae #x43 #xd3)
              (octets #x48 #x83 #x64 #x0e #xff #xc1 #xc0 #xbf)
              (octets #x88 #xc1 #x61 #x96 #xd0 #x7a #xbe #x94 #x10 #x54
                      #xd4 #x44 #xa8 #x20 #x05 #x95 #x04 #x0b #x81 #x66
                      #xe0 #x84 #xa6 #x2d #x1b #xff #xc0 #x5a #x83 #x9b
                      #xd9 #xab #x77 #xad #x94 #xe7 #x82 #x1d #xd7 #xf2
                      #xe6 #xc7 #xb3 #x35 #xdf #xdf #xcd #x5b #x39 #x60
                      #xd5 #xaf #x27 #x08 #x7f #x36 #x72 #xc1 #xab #x27
                      #x0f #xb5 #x29 #x1f #x95 #x87 #x31 #x60 #x65 #xc0
                      #x03 #xed #x4e #xe5 #xb1 #x06 #x3d #x50 #x07))))
      (dolist (huffman '(nil t))
        (let ((encoder (make-hpack-encoder :maximum-table-size 256
                                            :huffman huffman))
              (decoder (make-hpack-decoder :maximum-table-size 256))
              (blocks (if huffman huffman-blocks raw-blocks)))
          (loop for headers in header-lists
                for expected-block in blocks
                do (expect (hpack-encode-header-block encoder headers)
                           :to-equalp
                           expected-block)
                   (expect (header-pairs
                            (hpack-decode-header-block decoder expected-block))
                           :to-equalp
                           (mapcar (lambda (header)
                                     (list (ascii (car header))
                                           (ascii (cdr header))))
                                   headers))))))))

(describe "HPACK representations and state"
  (it "exposes public predicates for both stateful codec types"
    (dolist (entry (list (list (make-hpack-encoder) t nil) (list (make-hpack-decoder) nil t)))
      (destructuring-bind (codec encoder-p decoder-p) entry
        (expect (hpack-encoder-p codec) :to-equalp encoder-p)
        (expect (hpack-decoder-p codec) :to-equalp decoder-p))))

  (cl-weave:it-property "encodes indexed and incremental-indexing representations"
      ((name (cl-weave:gen-string :min-length 1 :max-length 31 :alphabet "xyz"))
       (value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcyz")))
    (let* ((encoder (make-hpack-encoder :huffman nil))
           (decoder (make-hpack-decoder))
           (indexed-block (hpack-encode-header-block
                           encoder (list (make-hpack-header :name ":method" :value "GET"
                                                            :representation :indexed))))
           (indexed (first (hpack-decode-header-block decoder indexed-block)))
           (block (hpack-encode-header-block
                   encoder (list (make-hpack-header :name name :value value
                                                    :representation :incremental-indexing))))
           (decoded (first (hpack-decode-header-block decoder block))))
      (expect indexed-block :to-equalp (octets 130))
      (expect (hpack-header-representation indexed) :to-equalp :indexed)
      (expect (aref block 0) :to-equalp 64)
      (expect (hpack-header-name decoded) :to-equalp (ascii name))
      (expect (hpack-header-value decoded) :to-equalp (ascii value))
      (expect (hpack-header-representation decoded) :to-equalp :incremental-indexing)
      (expect (hpack-table-count (hpack-encoder-table encoder)) :to-equalp 1)
      (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 1)
      (expect (hpack-table-entry-name (hpack-table-lookup (hpack-decoder-table decoder) 62))
              :to-equalp (ascii name))
      (expect (hpack-table-entry-value (hpack-table-lookup (hpack-encoder-table encoder) 62))
              :to-equalp (ascii value))))

  (cl-weave:it-property "preserves without-indexing and never-indexed representations"
      ((name (cl-weave:gen-string :min-length 1 :max-length 31 :alphabet "xyz"))
       (value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcyz")))
    (dolist (representation (quote (:without-indexing :never-indexed)))
      (let* ((encoder (make-hpack-encoder :huffman nil))
             (decoder (make-hpack-decoder))
             (header (make-hpack-header :name name :value value :representation representation))
             (block (hpack-encode-header-block encoder (list header)))
             (decoded (first (hpack-decode-header-block decoder block))))
        (expect block :to-equalp (concatenate (quote (vector (unsigned-byte 8))) (octets (if (eq representation :never-indexed) 16 0) (length name)) (ascii name) (octets (length value)) (ascii value)))
        (expect (hpack-header-name decoded) :to-equalp (ascii name))
        (expect (hpack-header-value decoded) :to-equalp (ascii value))
        (expect (hpack-header-representation decoded) :to-equalp representation)
        (expect (hpack-table-count (hpack-encoder-table encoder)) :to-equalp 0)
        (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0))))

  (cl-weave:it-property "accepts generated three-element headers with explicit representations"
      ((name (cl-weave:gen-string :min-length 1 :max-length 31 :alphabet "xyz"))
       (value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcyz")))
    (dolist (representation (quote (:without-indexing :never-indexed)))
      (let* ((encoder (make-hpack-encoder :huffman nil))
             (decoder (make-hpack-decoder))
             (block (hpack-encode-header-block encoder (list (list name value representation))))
             (decoded (first (hpack-decode-header-block decoder block))))
        (expect block :to-equalp (concatenate (quote (vector (unsigned-byte 8))) (octets (if (eq representation :never-indexed) 16 0) (length name)) (ascii name) (octets (length value)) (ascii value)))
        (expect (hpack-header-name decoded) :to-equalp (ascii name))
        (expect (hpack-header-value decoded) :to-equalp (ascii value))
        (expect (hpack-header-representation decoded) :to-equalp representation))))

  (cl-weave:it-property "emits and applies dynamic table size updates"
      ((size (cl-weave:gen-integer :min 0 :max 4096)))
    (check-size-update size))
  (it "emits and applies dynamic table size updates at fixed boundaries"
    (dolist (size (append (list 128 158 159 4096) (loop for boundary from 0 to 31 collect boundary)))
      (check-size-update size)))

  (cl-weave:it-property "rolls back dynamic table state when encoding fails"
      ((value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "xyz")))
    (let* ((headers (list (cons "x" value)))
           (encoded (hpack-encode-header-block (make-hpack-encoder :huffman nil) headers))
           (encoder (make-hpack-encoder :huffman nil :maximum-block-size (1- (length encoded)))))
      (signals hpack-limit-error (hpack-encode-header-block encoder headers))
      (expect (hpack-table-count (hpack-encoder-table encoder)) :to-equalp 0)
      (expect (hpack-table-size (hpack-encoder-table encoder)) :to-equalp 0)))

  (cl-weave:it-property "rolls back dynamic table state when decoding fails"
      ((value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abc")))
    (let* ((decoder (make-hpack-decoder))
           (good (hpack-encode-header-block (make-hpack-encoder :huffman nil)
                                            (list (cons "a" value))))
           (bad (concatenate (quote (vector (unsigned-byte 8))) good (octets 64 1))))
      (signals hpack-decoding-error (hpack-decode-header-block decoder bad))
      (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0)
      (expect (hpack-table-size (hpack-decoder-table decoder)) :to-equalp 0))))

(describe "HPACK fragmented decoding"
  (cl-weave:it-property "buffers every split and commits only when finish succeeds"
      ((value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abc")))
    (let ((block (hpack-encode-header-block (make-hpack-encoder :huffman nil)
                                            (list (cons "a" value)))))
      (loop for split from 0 to (length block)
            for decoder = (make-hpack-decoder)
            do (expect (hpack-decoder-feed decoder (subseq block 0 split)) :to-equalp split)
               (expect (hpack-decoder-buffered-size decoder) :to-equalp split)
               (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0)
               (expect (hpack-decoder-feed decoder (subseq block split)) :to-equalp (length block))
               (expect (header-pairs (hpack-decoder-finish decoder))
                       :to-equalp (list (list (ascii "a") (ascii value))))
               (expect (hpack-decoder-buffered-size decoder) :to-equalp 0)
               (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 1))))

  (cl-weave:it-property "retains failed fragments and applies finish options"
      ((value (cl-weave:gen-string :min-length 1 :max-length 31 :alphabet "abcyz")))
    (let ((block (hpack-encode-header-block (make-hpack-encoder :huffman nil) (list (cons "a" value)))))
      (loop for end from 1 below (length block)
            for decoder = (make-hpack-decoder)
            do (hpack-decoder-feed decoder (subseq block 0 end))
               (signals hpack-decoding-error (hpack-decoder-finish decoder))
               (expect (hpack-decoder-buffered-size decoder) :to-equalp end)
               (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0)
               (expect (eq (hpack-decoder-abort decoder) decoder) :to-equalp t)
               (expect (hpack-decoder-buffered-size decoder) :to-equalp 0)))
    (let* ((decoder (make-hpack-decoder))
           (block (hpack-encode-header-block (make-hpack-encoder :huffman nil)
                                             (list (cons "X" value)))))
      (hpack-decoder-feed decoder block)
      (signals hpack-decoding-error (hpack-decoder-finish decoder :validate-header-names t))
      (expect (hpack-decoder-buffered-size decoder) :to-equalp (length block))
      (hpack-decoder-abort decoder)))
  (it "applies finish limits to every static table entry"
    (loop for index from 1 to (hpack-static-table-count)
          for entry = (hpack-static-table-entry index)
          for size = (+ 32 (length (hpack-table-entry-name entry)) (length (hpack-table-entry-value entry)))
          for decoder = (make-hpack-decoder)
          do (hpack-decoder-feed decoder (octets (logior 128 index)))
             (signals hpack-limit-error (hpack-decoder-finish decoder :max-fields 1 :max-header-bytes (1- size)))
             (expect (hpack-decoder-buffered-size decoder) :to-equalp 1)
             (expect (header-pairs (hpack-decoder-finish decoder :max-fields 1 :max-header-bytes size))
                     :to-equalp (list (list (hpack-table-entry-name entry) (hpack-table-entry-value entry))))
             (expect (hpack-decoder-buffered-size decoder) :to-equalp 0)))

  (cl-weave:it-property "rejects fragments beyond the block limit before buffering them"
      ((limit (cl-weave:gen-integer :min 0 :max 128)))
    (let ((decoder (make-hpack-decoder :maximum-block-size limit))
          (fragment (make-array limit :element-type (quote (unsigned-byte 8)) :initial-element 130)))
      (hpack-decoder-feed decoder fragment)
      (signals hpack-limit-error (hpack-decoder-feed decoder (octets 132)))
      (expect (hpack-decoder-buffered-size decoder) :to-equalp limit))))

(describe "HPACK malformed input and resource limits"
  (it "rejects duplicate keyword arguments"
    (signals hpack-codec-error (make-hpack-header :name "b" :name "b" :value "c"))
    (signals hpack-codec-error (make-hpack-table :maximum-size 2 :max-size 2)))

  (it "rejects extra positional header arguments"
    (signals hpack-codec-error (make-hpack-header "a" "b" :auto :unexpected)))

  (it "rejects improper and circular header sequences"
    (signals hpack-codec-error
      (hpack-encode-header-block (make-hpack-encoder)
                                 (cons (cons "a" "b") (cons "c" "d"))))
    (let ((headers (list (cons "a" "b"))))
      (setf (cdr headers) headers)
      (signals hpack-codec-error (hpack-encode-header-block (make-hpack-encoder) headers)))
    (let ((headers (list (cons "a" "b"))))
      (setf (cdr (first headers)) (first headers))
      (signals hpack-codec-error (hpack-encode-header-block (make-hpack-encoder) headers)))
    (signals hpack-codec-error
      (hpack-encode-header-block (make-hpack-encoder) (list (cons "a" (cons "b" "c"))))))

  (it "rejects all invalid one-octet indices and misplaced one-octet updates"
    (dolist (index (cons 0 (loop for i from 62 to 126 collect i)))
      (signals hpack-decoding-error
        (hpack-decode-header-block (make-hpack-decoder) (octets (logior 128 index)))))
    (loop for size from 0 below 31
          for update = (logior 32 size)
          do (signals hpack-decoding-error
               (hpack-decode-header-block (make-hpack-decoder) (octets 130 update)))
             (signals hpack-decoding-error
               (hpack-decode-header-block (make-hpack-decoder) (octets update update update)))))

  (cl-weave:it-property "enforces encoder and decoder limits"
      ((value (cl-weave:gen-string :min-length 0 :max-length 128 :alphabet "abc"))
       (table-size (cl-weave:gen-integer :min 0 :max 128)))
    (let* ((field (cons "a" value))
           (header-size (+ 33 (length value)))
           (block (make-array 2 :element-type (quote (unsigned-byte 8)) :initial-element 130))
           (update (hpack-encode-integer (1+ table-size) 5 32)))
      (signals hpack-limit-error (hpack-encode-header-block (make-hpack-encoder :maximum-field-count 1) (list field field)))
      (signals hpack-limit-error (hpack-encode-header-block (make-hpack-encoder :maximum-header-list-size (1- header-size)) (list field)))
      (signals hpack-limit-error (hpack-decode-header-block (make-hpack-decoder :maximum-block-size 1) block))
      (signals hpack-decoding-error (hpack-decode-header-block (make-hpack-decoder :maximum-table-size table-size) update)))))
(describe "HPACK Phase 3a APIs"
  (cl-weave:it-property "validates HTTP/2 header names when enabled"
      ((name (cl-weave:gen-string :min-length 1 :max-length 31 :alphabet "abcdefghijklmnopqrstuvwxyz-")))
    (let* ((pseudo (concatenate (quote string) ":" name))
           (upper (concatenate (quote string) "X" name))
           (bad-space (concatenate (quote string) name " "))
           (block (hpack-encode-header-block (make-hpack-encoder :huffman nil) (list (cons upper "y"))))
           (pseudo-block (hpack-encode-header-block (make-hpack-encoder :huffman nil) (list (cons pseudo "x")))))
      (expect (hpack-valid-header-name-p name) :to-equalp t)
      (expect (hpack-valid-header-name-p pseudo) :to-equalp t)
      (expect (hpack-valid-header-name-p upper) :to-equalp nil)
      (expect (hpack-valid-header-name-p bad-space) :to-equalp nil)
      (expect (hpack-valid-header-name-p (vector #\x)) :to-equalp nil)
      (expect (length (hpack-decode-header-block (make-hpack-decoder) block)) :to-equalp 1)
      (signals hpack-decoding-error (hpack-decode-header-block (make-hpack-decoder) block :validate-header-names t))
      (signals hpack-decoding-error (hpack-decode-header-block (make-hpack-decoder :validate-header-names t) block))
      (signals hpack-decoding-error (hpack-decode-header-block (make-hpack-decoder :validate-header-names t) block :validate-header-names nil))
      (expect (header-pairs (hpack-decode-header-block (make-hpack-decoder :validate-header-names t) pseudo-block)) :to-equalp (list (list (ascii pseudo) (ascii "x"))))))

  (cl-weave:it-property "applies per-call decode limits without changing decoder defaults"
      ((count (cl-weave:gen-integer :min 1 :max 31))
       (length (cl-weave:gen-integer :min 0 :max 128)))
    (let* ((bytes (* count 42))
           (decoder (make-hpack-decoder :maximum-field-count count :maximum-header-list-size bytes))
           (block (make-array count :element-type (quote (unsigned-byte 8)) :initial-element 130))
           (extra (make-array (1+ count) :element-type (quote (unsigned-byte 8)) :initial-element 130))
           (value (make-string length :initial-element #\a))
           (large-block (hpack-encode-header-block (make-hpack-encoder :huffman nil) (list (cons "x" value))))
           (large-size (+ 33 length)))
      (signals hpack-limit-error (hpack-decode-header-block decoder block :max-fields (1- count)))
      (signals hpack-limit-error (hpack-decode-header-block decoder block :max-header-bytes (1- bytes)))
      (expect (length (hpack-decode-header-block decoder block :max-fields count :max-header-bytes bytes)) :to-equalp count)
      (signals hpack-limit-error (hpack-decode-header-block decoder extra :max-fields (1+ count)))
      (expect (hpack-decoder-maximum-field-count decoder) :to-equalp count)
      (expect (hpack-decoder-maximum-header-list-size decoder) :to-equalp bytes)
      (expect (length (hpack-decode-header-block decoder block)) :to-equalp count)
      (signals hpack-limit-error (hpack-decode-header-block (make-hpack-decoder) large-block :max-header-bytes (1- large-size)))
      (expect (length (hpack-decode-header-block (make-hpack-decoder) large-block :max-header-bytes large-size)) :to-equalp 1)
      (when (> large-size bytes)
        (signals hpack-limit-error (hpack-decode-header-block decoder large-block :max-header-bytes large-size)))))

  (cl-weave:it-property "uses never-indexed for predicate-matched stateful fields"
      ((value (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abc")))
    (dolist (field (list (cons ":method" "GET") (cons "x" value)))
      (let* ((encoder (make-hpack-encoder :huffman nil))
             (decoder (make-hpack-decoder))
             (header (make-hpack-header :name (car field) :value (cdr field) :representation (if (equal (car field) ":method") :indexed :auto)))
             (block (hpack-encode-header-block encoder (list header)
                      :sensitive-predicate (lambda (name value)
                                             (and (equalp name (ascii (car field)))
                                                  (equalp value (ascii (cdr field)))))))
             (decoded (first (hpack-decode-header-block decoder block))))
        (expect (logand (aref block 0) 240) :to-equalp 16)
        (expect (hpack-header-name decoded) :to-equalp (ascii (car field)))
        (expect (hpack-header-value decoded) :to-equalp (ascii (cdr field)))
        (expect (hpack-header-representation decoded) :to-equalp :never-indexed)
        (expect (hpack-table-count (hpack-encoder-table encoder)) :to-equalp 0)
        (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 0))))

  (cl-weave:it-property "encodes only static matches and applies limits without retaining state"
      ((value (cl-weave:gen-string :min-length 0 :max-length 128 :alphabet "ayz")))
    (check-static-encoding value))
  (it "encodes only static matches and applies limits without retaining state at fixed boundaries"
    (dolist (value (list (make-string 127 :initial-element #\a) (make-string 128 :initial-element #\a)))
      (check-static-encoding value)))

  (cl-weave:it-property "enforces decoder table size changes made by the local setting"
      ((size (cl-weave:gen-integer :min 0 :max 128)))
    (check-decoder-size-setting size))
  (it "enforces decoder table size changes made by the local setting at fixed boundaries"
    (check-decoder-size-setting 128))
  (cl-weave:it-property "limits Huffman literal output before committing decoder state"
      ((length (cl-weave:gen-integer :min 8 :max 1032)))
    (let* ((decoder (make-hpack-decoder))
           (seed (hpack-encode-header-block (make-hpack-encoder :huffman nil) (list (cons "seed" "state"))))
           (block (hpack-encode-header-block (make-hpack-encoder :huffman t) (list (cons "x" (make-string length :initial-element #\a))))))
      (expect (length (hpack-decode-header-block decoder seed)) :to-equalp 1)
      (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 1)
      (signals hpack-limit-error (hpack-decode-header-block decoder block :max-header-bytes (+ 32 length)))
      (expect (header-pairs (hpack-decode-header-block (make-hpack-decoder) block :max-header-bytes (+ 33 length)))
              :to-equalp (list (list (ascii "x") (ascii (make-string length :initial-element #\a)))))
      (expect (hpack-table-count (hpack-decoder-table decoder)) :to-equalp 1)
      (expect (hpack-table-entry-name (hpack-table-lookup (hpack-decoder-table decoder) 62)) :to-equalp (ascii "seed"))
      (expect (hpack-table-entry-value (hpack-table-lookup (hpack-decoder-table decoder) 62)) :to-equalp (ascii "state")))))
