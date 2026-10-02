(in-package http2/core)

(defsection @gzip-decoding (:title "Gzip decoding")
  "Gzip encoded data are automatically decoded.

 That is, VANILLA-HTTP2-STREAM inherits from GZIP-DECODING-MIXIN. This class
 specializes APPLY-DATA-FRAME and few other generic functions to check whether
 there is 'Content-encoding: gzip' in headers, and if so, decrypt data before
 they are passed further."
  (gzip-decoding-mixin class)
  (*zip-buffer-size* variable))

(defclass gzip-decoding-mixin ()
  ((dstate :accessor get-dstate :initarg :dstate))
  (:documentation "Decompresses received gzip data when appropriate.")
  (:default-initargs :dstate nil))

(defun gzip-header-present (stream)
  "Check whether Content-encoding: gzip is in the headers."
  (equal (cdr (assoc "content-encoding" (get-headers stream) :test 'equal)) "gzip"))

(defmethod process-end-headers :after (connection (stream gzip-decoding-mixin))
  (when (gzip-header-present stream)
    (setf (get-dstate stream) (chipz:make-dstate 'chipz:gzip))))

(defvar *zip-buffer-size* 4096
  "Size of buffer used for decoded gzipped data.")

(defmethod apply-data-frame :around ((stream gzip-decoding-mixin) payload start end)
  "When there is a `Content-Encoding: gzip' header, decompress the data and call next
APPLY-DATA-FRAME methods.

Allocate a buffer and decode the incoming data to it. START and END tracks how
much octets is left.

Window update should reflect (1) where is START when
nofurther decryption is possible, and (2) what part of sent data was reported
as successful. But presently, we acknowledge all."
  ;; 20240607 TODO: Window update should go elsewhere
  (write-window-update-frame (get-connection stream) (- end start))
  (write-window-update-frame stream (- end start))
  (if (get-dstate stream)
      (let* ((buffer (make-array *zip-buffer-size* :element-type '(unsigned-byte 8))))
        (loop
          (multiple-value-bind (consumed produced)
              (chipz:decompress buffer (get-dstate stream) payload :input-start start
                                                                   :input-end end)
            (when (and (zerop consumed) (zerop produced)) (return))
            (when (plusp produced)
              (call-next-method stream buffer 0 produced))
            (incf start consumed))))
      (call-next-method)))
