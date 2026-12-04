(in-package http2/tests/frames)

;;;; In-process client and server connections that exchange frames through buffers.

(defclass pair-client (client-http2-connection write-buffer-connection-mixin) ())
(defclass pair-server (server-http2-connection write-buffer-connection-mixin) ())

(defun take-octets (connection)
  "Frames queued by CONNECTION; empties its queue."
  (let* ((buffer (get-to-write connection))
         (octets (coerce buffer '(simple-array (unsigned-byte 8) (*)))))
    (setf (fill-pointer buffer) 0)
    octets))

(defun pump (from to)
  "Deliver frames queued by FROM to TO."
  (let ((octets (take-octets from)))
    (when (plusp (length octets))
      (process-frames to octets))))

(defun make-pair (&rest server-args)
  "Client and server after the preface and the SETTINGS exchange."
  (let* ((client (make-instance 'pair-client))
         (server (apply #'make-instance 'pair-server server-args))
         (octets (take-octets client)))
    (write-settings-frame server (http2/core::get-settings server))
    (process-frames server (subseq octets (length +client-preface-start+)))
    (pump server client)
    (pump client server)
    (values client server)))

(defun server-side (stream server)
  "The stream of SERVER with the id of client STREAM."
  (find (http2/core::get-stream-id stream) (get-streams server)
        :key #'http2/core::get-stream-id))

(defun open-request (client &key (end-stream nil))
  "Open a GET request stream on CLIENT."
  (let ((stream (create-new-local-stream client)))
    (send-headers stream '((:method "GET") (:scheme "https") (:path "/") (:authority "test"))
                  :end-stream end-stream)
    stream))

(defun frame-summary (octets)
  "(TYPE STREAM-ID) of each frame in OCTETS; RST_STREAM also gets its error code."
  (loop with start = 0
        while (< start (length octets))
        collect (let ((length (aref/wide octets start 3))
                      (type (aref octets (+ start 3)))
                      (id (aref/wide octets (+ start 5) 4)))
                  (prog1 (if (= type 3)
                             (list type id (aref/wide octets (+ start 9) 4))
                             (list type id))
                    (incf start (+ 9 length))))))
