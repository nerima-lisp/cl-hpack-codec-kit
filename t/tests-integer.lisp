(in-package #:hpack-codec/test)

(describe "HPACK integer RFC vectors"
  (it "encodes and decodes all RFC 7541 C.1 vectors"
    (dolist (case (list (list 10 5 (octets 10))
                        (list 1337 5 (octets #x1f #x9a #x0a))
                        (list 42 8 (octets 42))))
      (destructuring-bind (value width encoded) case
        (expect (hpack-encode-integer value width 0) :to-equalp encoded)
        (multiple-value-bind (decoded position) (hpack-read-integer encoded 0 width)
          (expect decoded :to-equalp value)
          (expect position :to-equalp (length encoded)))))))

(describe "HPACK integer rejection"
  (cl-weave:it-property "rejects invalid values, widths and overlapping flags"
      ((value (cl-weave:gen-integer :min 1 :max 1001)))
    (signals hpack-codec-error (hpack-encode-integer (- value) 5 0))
    (dolist (width '(0 9))
      (signals hpack-codec-error (hpack-encode-integer value width 0))
      (signals hpack-codec-error (hpack-read-integer (octets 0) 0 width)))
    (loop for width from 1 to 8
          do (signals hpack-codec-error (hpack-encode-integer value width 1))))
  (it "rejects invalid type, truncated encodings, and out-of-bound values"
    (signals hpack-codec-error (hpack-encode-integer nil 5 0))
    (loop for width from 1 to 8
          for mask = (1- (ash 1 width))
          do (signals hpack-codec-error (hpack-read-integer (octets) 0 width))
             (signals hpack-codec-error (hpack-read-integer (octets 0) 1 width))
             (signals hpack-codec-error (hpack-read-integer (octets mask) 0 width))
             (loop for continuation from #x80 to #xff do (signals hpack-codec-error (hpack-read-integer (octets mask continuation) 0 width)))
             (loop for exponent from 1 to 62
                   for value = (ash 1 exponent)
                   for encoded = (hpack-encode-integer value width 0 :maximum (ash 1 62))
                   do (signals hpack-codec-error
                        (hpack-read-integer encoded 0 width :maximum (1- value))))
             (loop for count from 4 to 7
                   for encoded = (make-array (1+ count) :element-type '(unsigned-byte 8)
                                              :initial-element #xff)
                   do (setf (aref encoded 0) mask)
                      (signals hpack-codec-error (hpack-read-integer encoded 0 width))))
    (loop for width from 1 to 5
          for mask = (1- (ash 1 width))
          do (loop for count from 3 to 6
                   for encoded = (make-array (+ count 2) :element-type '(unsigned-byte 8)
                                              :initial-element #x80)
                   do (setf (aref encoded 0) mask
                            (aref encoded (1- (length encoded))) 0)
                      (signals hpack-codec-error
                        (hpack-read-integer encoded 0 width :maximum 31))))))

(describe "prefixed integer round trip"
  (cl-weave:it-property "round trips values and preserves flags for every prefix width"
      ((value (cl-weave:gen-integer :min 0 :max 16777216)))
    (loop for width from 1 to 8
          for mask = (1- (ash 1 width))
          for flags = (logand #xaa (lognot mask))
          for encoded = (hpack-encode-integer value width flags)
          do (expect (logand (aref encoded 0) (lognot mask)) :to-equalp flags)
             (multiple-value-bind (decoded position) (hpack-read-integer encoded 0 width)
               (expect decoded :to-equalp value)
               (expect position :to-equalp (length encoded)))))
  (it "round trips each prefix and continuation boundary"
    (loop for width from 1 to 8
          for mask = (1- (ash 1 width))
          do (dolist (value (list 0 (1- mask) mask (1+ mask)
                                  (+ mask 127) (+ mask 128) (+ mask 16383)
                                  (+ mask 16384) #xffffffff #x100000000))
               (let* ((maximum #xffffffffffff)
                      (encoded (hpack-encode-integer value width 0 :maximum maximum)))
                 (multiple-value-bind (decoded position)
                     (hpack-read-integer encoded 0 width :maximum maximum)
                   (expect decoded :to-equalp value)
                   (expect position :to-equalp (length encoded))))))))
