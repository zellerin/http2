(mgl-pax:define-package #:http2/stream-overlay
    (:use #:cl #:http2/core #:http2/utils #:mgl-pax)
  (:import-from #:anaphora #:acond #:awhen #:aif #:it))

(in-package http2/stream-overlay)

(mgl-pax:defsection @stream-based-connection
    (:title "Connections using CL streams")
  (stream-based-connection-mixin class)
  (get-scheduler generic-function)
  (get-lock generic-function)
  (process-pending-frames function))

#+unused
(defun write-frame-header (stream length type flags http-stream R)
  "Write a frame header to STREAM."
  (write-sequence
   (write-frame-header-to-vector
    (make-octet-buffer 9) 0 length type flags (get-stream-id http-stream) R)
   stream))

(defun process-pending-frames (connection &optional just-pending (initial-action #'parse-frame-header) (initial-size 9))
  "@FRAME-HANDLER built atop CL streams.

Read and process frames on the input stream taken from the CONNECTION's network-stream.

Finish normally when either

- peer closes connection (END-OF-FILE, CONNECTION-ERROR condition or CL+SSL::SSL-ERROR was signalled), or
- JUST-PENDING was true, we are at a frame border and there is no additional input on the stream

This is to be called on client when the initial request was send, or on server
to serve requests.

May block."
  (declare (stream-based-connection-mixin connection))
  (loop
    with frame-action = initial-action
    and size = initial-size
    and stream = (get-network-stream connection)
    ;; Reusable buffer for 9-byte frame headers (the common case).
    ;; Payload buffers vary in size and are allocated per frame.
    and header-buf = (make-octet-buffer 9)
    ;; Prevent ending when waiting for payload
    while (or (null just-pending)
              (listen stream)
              (not (eql #'parse-frame-header frame-action)))
    do
       (ignore-errors (force-output stream))
       (let* ((buffer (cond ((= size 9) header-buf)
                            (t (make-octet-buffer size))))
              (read (read-sequence buffer stream :end size)))
         (cond
           ((= size read)
            (multiple-value-setq
                (frame-action size)
              (funcall frame-action connection buffer 0 size)))
           ;; The connection just closes without goaway
           ((and (zerop read) (equal frame-action #'parse-frame-header))
            (return))
           (t
            (error 'end-of-file :stream (get-network-stream connection))))
         #-debug (when (null size) (error "Bad handler for ~a" buffer)))))

(defun read-frame (connection &optional (network-stream (get-network-stream connection)))
  "Read one frame related to the CONNECTION from STREAM. Flush outstanding data to
write, read the header and process it."
  (declare (inline make-octet-buffer)
           (stream-based-connection-mixin))
  (flush-http2-data connection)
  (let ((buffer (make-octet-buffer 9)))
    (declare (dynamic-extent buffer))
    (when (< (read-sequence buffer network-stream) 9)
      (error 'end-of-file :stream connection))
    (multiple-value-bind (receive-fn length)
        (parse-frame-header connection buffer)
      (declare (compiled-function receive-fn)
               ((unsigned-byte 24) length))
      (loop while (not (equal #'parse-frame-header receive-fn))
            do
               (let* ((frame-content (make-octet-buffer length))
                      (read (read-sequence frame-content network-stream)))
                 (when (< read length)
                   (error 'end-of-file :stream connection))
                 (multiple-value-setq (receive-fn length)
                   (funcall receive-fn connection frame-content))))
      (force-output network-stream))))

;; Note: this is exported from http2/core now (data.lisp), to be fixed.
(defun make-transport-output-stream (http2-stream charset gzip)
  "An OUTPUT-STREAM built atop HTTP2-STREAM with possible translating CHARSET to
octets and compression (if GZIP set)."
  (let* ((transport (make-instance 'payload-output-stream :base-http2-stream http2-stream)))
    (when gzip
      (setf transport (gzip-stream:make-gzip-output-stream transport)))
    (when charset
      (setf transport
            (flexi-streams:make-flexi-stream
             transport
             :external-format charset)))
    transport))
