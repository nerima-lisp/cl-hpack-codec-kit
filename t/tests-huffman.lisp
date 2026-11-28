(in-package #:hpack-codec/test)

(describe "HPACK Huffman RFC vectors"
  (it "encodes and decodes all listed RFC 7541 C.4 strings"
    (dolist (case (list (list "www.example.com"
                             (octets #xf1 #xe3 #xc2 #xe5 #xf2 #x3a #x6b #xa0 #xab #x90 #xf4 #xff))
                        (list "no-cache" (octets #xa8 #xeb #x10 #x64 #x9c #xbf))))
      (destructuring-bind (text encoded) case
        (expect (hpack-huffman-encode (ascii text)) :to-equalp encoded)
        (expect (hpack-huffman-decode encoded) :to-equalp (ascii text))))))

(describe "HPACK Huffman length limits"
  (cl-weave:it-property "accepts the exact input and output lengths and rejects one less"
      ((bytes (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 256)
                                  :min-length 1 :max-length 33)))
    (let* ((input (map '(vector (unsigned-byte 8)) (lambda (x) (mod x 256)) bytes))
           (size (length input))
           (encoded (hpack-huffman-encode input :maximum-length size)))
      (expect (hpack-huffman-decode encoded :maximum-length size) :to-equalp input)
      (signals hpack-limit-error (hpack-huffman-encode input :maximum-length (1- size)))
      (signals hpack-limit-error (hpack-huffman-decode encoded :maximum-length (1- size))))))

(describe "HPACK Huffman malformed inputs"
  (it "rejects zero padding after complete zero symbols"
    (loop for count from 1 to 4
          for input = (make-array count :element-type '(unsigned-byte 8) :initial-element 0)
          do (signals hpack-codec-error (hpack-huffman-decode input))))
  (cl-weave:it-property "rejects an extra all-ones octet after an encoded sequence"
      ((bytes (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 256)
                                  :min-length 0 :max-length 32)))
    (let* ((input (map '(vector (unsigned-byte 8)) (lambda (x) (mod x 256)) bytes))
           (encoded (hpack-huffman-encode input))
           (invalid (concatenate '(vector (unsigned-byte 8)) encoded (octets #xff))))
      (signals hpack-codec-error (hpack-huffman-decode invalid)))))

(describe "HPACK Huffman round trip"
  (cl-weave:it-property "round trips generated octet sequences including empty sequences"
      ((shape (cl-weave:gen-integer :min 0 :max 2))
       (bytes (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 256)
                                 :min-length 0 :max-length 256)))
    (let ((input (case shape
                   (0 (map '(vector (unsigned-byte 8)) #'identity
                           (loop for code from 32 below 127 collect code)))
                   (1 (map '(vector (unsigned-byte 8)) #'identity
                           (loop for code below 256 collect code)))
                   (otherwise
                    (map '(vector (unsigned-byte 8)) (lambda (x) (mod x 256)) bytes)))))
      (expect (hpack-huffman-decode (hpack-huffman-encode input)) :to-equalp input)))
  (it "round trips every individual octet and the complete octet alphabet"
    (loop for value below 256
          for input = (octets value)
          do (expect (hpack-huffman-decode (hpack-huffman-encode input)) :to-equalp input))
    (let ((input (map '(vector (unsigned-byte 8)) #'identity
                      (loop for value below 256 collect value))))
      (expect (hpack-huffman-decode (hpack-huffman-encode input)) :to-equalp input))))
(describe "HPACK Huffman code table validation"
  (it "accepts both complete one-bit code tables and rejects duplicates"
    (dolist (codes '(#(0 1) #(1 0)))
      (let ((root (hpack-codec::%hpack-build-huffman-tree codes #(1 1))))
        (loop for bit below 2
              for node = (if (zerop bit)
                             (hpack-codec::%hpack-huffman-node-zero root)
                             (hpack-codec::%hpack-huffman-node-one root))
              do (expect (aref codes (hpack-codec::%hpack-huffman-node-symbol node))
                         :to-equalp bit))))
    (loop for bit below 2
          do (expect (handler-case
                         (progn (hpack-codec::%hpack-build-huffman-tree
                                 (vector bit bit) #(1 1)) :accepted)
                       (simple-error (condition) (simple-condition-format-control condition)))
                     :to-equal "HPACK Huffman table contains a duplicate code.")))
  (it "rejects prefix collisions for both one-bit prefixes"
    (loop for bit below 2
          do (expect (handler-case
                         (progn (hpack-codec::%hpack-build-huffman-tree
                                 (vector bit (* bit 2)) #(1 2)) :accepted)
                       (simple-error (condition) (simple-condition-format-control condition)))
                     :to-equal "HPACK Huffman table contains a prefix collision.")))
  (it "reports explicit EOS with its specific reason"
    (expect (handler-case
                (progn (hpack-huffman-decode (octets #xff #xff #xff #xfc)) :decoded)
              (hpack-codec-error (condition) (hpack-codec-error-detail condition)))
            :to-equal :huffman-eos)))
