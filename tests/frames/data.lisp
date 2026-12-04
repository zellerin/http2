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


(defclass body-server-stream (server-stream body-collecting-mixin) ())

(defclass gzip-server-stream (server-stream header-collecting-mixin gzip-decoding-mixin) ())

(defun window-update-increments (octets)
  "Increments of the WINDOW_UPDATE frames in OCTETS."
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (loop with start = 0
          while (< start (length octets))
          for length = (aref/wide octets start 3)
          when (= 8 (aref octets (+ start 3)))
            collect (ldb (byte 31 0) (aref/wide octets (+ start 9) 4))
          do (incf start (+ 9 length)))))

(fiasco:deftest empty-data-sends-no-window-update/test ()
  "§6.9: an empty DATA frame must not be answered with WINDOW_UPDATE 0."
  (multiple-value-bind (client server) (make-pair :stream-class 'body-server-stream)
    (let ((stream (open-request client)))
      (pump client server)
      (write-data-frame stream (make-octet-buffer 0) :end-stream t)
      (pump client server)
      (fiasco:is (null (window-update-increments (get-to-write server))))))
  (multiple-value-bind (client server) (make-pair :stream-class 'gzip-server-stream)
    (let ((stream (open-request client)))
      (pump client server)
      (handler-bind ((warning #'muffle-warning))
        (write-data-frame stream (make-octet-buffer 0) :end-stream t)
        (pump client server))
      (fiasco:is (null (window-update-increments (get-to-write server)))))))

(fiasco:deftest data-credits-its-own-octets/test ()
  "WINDOW_UPDATE credits the DATA payload, not the whole buffer it came in."
  (multiple-value-bind (client server) (make-pair :stream-class 'body-server-stream)
    (let ((stream (open-request client)))
      (pump client server)
      (write-data-frame stream (make-initialized-octet-buffer #(1 2 3)) :end-stream t)
      (pump client server)
      (fiasco:is (equal '(3 3) (window-update-increments (get-to-write server))))
      (pump server client)
      (fiasco:is (= 65535 (get-peer-window-size client)))
      (fiasco:is (= 65535 (get-peer-window-size stream))))))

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
