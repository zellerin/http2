(in-package http2/tests/frames)

(fiasco:deftest write-data-frame/test ()
  "Write some data frames and test the content"
  (let ((iota-5  (make-initialized-octet-buffer #(1 2 3 4 5)))
        (padding (make-initialized-octet-buffer #(10 11 12))))
    (handler-bind ((http2/core::no-payload-action 'muffle-warning))
      (test-write-parse-fn #'write-data-frame
                           nil
                           #(0 0 5 0 0 0 0 0 42 1 2 3 4 5)
                           iota-5)

      (test-write-parse-fn #'write-data-frame
                           nil
                           #(0 0 5 0 1 0 0 0 42 1 2 3 4 5)
                           iota-5
                           :end-stream t)

      (test-write-parse-fn #'write-data-frame
                           nil
                           #(0 0 9 0 8 0 0 0 42 3 1 2 3 4 5 10 11 12)
                           iota-5
                           :padded padding)

      ;; Test empty body
      (test-write-parse-fn #'write-data-frame
                           nil
                           #(0 0 4 0 8 0 0 0 42 3 10 11 12)
                           (make-octet-buffer 0)
                           :padded padding))))


(defclass test-buffered-stream (http2-stream http2-connection write-buffer-connection-mixin)
  ((snippets        :accessor get-snippets        :initarg :snippets))
  (:default-initargs :snippets nil :stream-id 0))

(defmethod http2/core::write-buffered-frame ((stream test-buffered-stream) buffer offset size end-stream)
  (push (make-array size :initial-contents (subseq buffer offset (+ offset size)))
        (get-snippets stream))
  (when end-stream (push :end-stream (get-snippets stream))))

(defmethod flush-http2-data ((stream test-buffered-stream))
  (push :end-stream (get-snippets stream)))

(defun test-buffered-frame-output (window frame-size process-fn)
  (let ((http2/core::*default-stream-buffer-size* 20)
        (test-stream (make-instance 'test-buffered-stream :peer-window-size window :max-peer-frame-size frame-size)))
    (declare (dynamic-extent test-stream))
    (setf (get-connection test-stream) test-stream)
    (funcall process-fn test-stream)
    (reverse (mapcar (lambda (s) (if (vectorp s) (length s) s))
                     (get-snippets test-stream)))))

(fiasco:deftest buffered-output/test ()
  "Test that incoming buffered data are properly split to data frames."
  (macrolet ((@ ((peer-window-size max-frame-size) &body body)
                 `(test-buffered-frame-output ,peer-window-size ,max-frame-size
                   (lambda (test-stream) ,@body))))
    (fiasco:is (equalp
                '(4 4 :end-stream 2 :end-stream)
                (@ (20 4)
                   (write-sequence-to-stream test-stream #(1 2 3 4 5 6 7 8 9 10) 0 10)
                   (flush-stream-buffer test-stream nil))))))

(fiasco:deftest body-collecting/test ()
  "BODY-COLLECTING-MIXIN keeps all slices in order, and extends a preset body."
  (let ((stream (make-instance 'http2/core::body-collecting-mixin))
        (frame (make-array 20000 :element-type '(unsigned-byte 8)))
        (expected '()))
    (dotimes (i (length frame)) (setf (aref frame i) (mod (* i 7) 256)))
    (dotimes (k 500)
      (let ((start (mod (* k 13) 100)) (end (- (length frame) (mod (* k 7) 100))))
        (http2/core::append-to-body stream frame start end)
        (push (subseq frame start end) expected)))
    (let ((body (get-body stream)))
      (fiasco:is (typep body '(vector (unsigned-byte 8))))
      (fiasco:is (equalp (apply #'concatenate '(vector (unsigned-byte 8)) (reverse expected))
                         body))))
  (let ((stream (make-instance 'http2/core::body-collecting-mixin
                               :body (make-initialized-octet-buffer #(1 2 3)))))
    (http2/core::append-to-body stream #(9 4 5 9) 1 3)
    (fiasco:is (equalp #(1 2 3 4 5) (get-body stream)))))

(fiasco:deftest body-collecting-is-linear/test ()
  "Receiving 8 MiB in 16 KiB DATA frames takes well under a second."
  (with-dummy-stream (stream)
    (let ((frame (make-array 16384 :element-type '(unsigned-byte 8)))
          (start (get-internal-real-time)))
      (dotimes (k 512)
        (http2/core::apply-data-frame stream frame 0 (length frame)))
      (fiasco:is (= (* 512 16384) (length (get-body stream))))
      (fiasco:is (< (- (get-internal-real-time) start) internal-time-units-per-second)))))
