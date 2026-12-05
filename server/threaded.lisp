(in-package #:http2/server/threaded)

(defclass threaded-dispatcher (base-dispatcher)
  ((connections :accessor get-connections :initarg :connections)
   (workers :accessor get-workers :initform nil
            :documentation
            "(THREAD . SOCKET) for each connection thread that is still running.")
   (workers-lock :reader get-workers-lock
                 :initform (bt:make-lock "http2 connection threads")))
  (:documentation
   "Specialize DO-NEW-CONNECTION to process new connections each in a separate thread. ")
  (:default-initargs :connections (make-array 10 :fill-pointer 0 :adjustable t)))

(defun track-connection (dispatcher connection)
  (with-slots (connections) dispatcher
    (let ((empty (position nil connections)))
      (if empty (setf (aref connections empty) connection)
          (vector-push-extend connection connections)))))

(defclass tls-threaded-dispatcher (tls-dispatcher-mixin threaded-dispatcher)
  ())

(defclass detached-tls-threaded-dispatcher (detached-server-mixin tls-threaded-dispatcher)
  ())

(defclass detached-threaded-dispatcher (detached-server-mixin threaded-dispatcher)
  ())
(defclass detached-single-client-dispatcher (detached-server-mixin single-client-dispatcher)
  ())

(defmethod do-new-connection (listening-socket (dispatcher threaded-dispatcher))
  (let ((socket (usocket:socket-accept listening-socket
                                       :element-type '(unsigned-byte 8)))
        (context cl+ssl::*ssl-global-context*)
        (connection (make-connection-object dispatcher)))
    (track-connection dispatcher connection)
    ;; Hold the lock until registered, so a short-lived thread cannot unregister first.
    (bt:with-lock-held ((get-workers-lock dispatcher))
      (push
       (cons
        (bt:make-thread
         (lambda ()
           (cl+ssl:with-global-context (context)
             (unwind-protect
                  (with-standard-handlers ()
                    (restart-case
                        (with-open-stream (stream (server-socket-stream socket dispatcher))
                          (http2/server::process-server-stream stream
                                                               :connection connection))
                      (kill-client-connection () nil)))
               (setf (aref (get-connections dispatcher) (position connection (get-connections dispatcher)))
                     nil)               ; FIXME:
               (bt:with-lock-held ((get-workers-lock dispatcher))
                 (setf (get-workers dispatcher)
                       (remove (bt:current-thread) (get-workers dispatcher)
                               :key #'car))))))
         ;; TODO: peer IP and port to name?
         :name "HTTP2 server thread for connection")
        socket)
       (get-workers dispatcher)))))

(defun stop-connection-threads (dispatcher &key (timeout 5))
  "Shut down the sockets of DISPATCHER's connection threads, so blocked reads end,
and wait up to TIMEOUT seconds for the threads to finish."
  (let ((workers (bt:with-lock-held ((get-workers-lock dispatcher))
                   (remove (bt:current-thread) (get-workers dispatcher) :key #'car))))
    (dolist (worker workers)
      (handler-case (usocket:socket-shutdown (cdr worker) :io)
        ;; Already closed by its thread.
        (error () nil)))
    (loop with deadline = (+ (get-internal-real-time)
                             (* timeout internal-time-units-per-second))
          while (and (some (lambda (worker) (bt:thread-alive-p (car worker))) workers)
                     (< (get-internal-real-time) deadline))
          do (sleep 0.01))
    (values)))

(defmethod stop-server :after ((dispatcher threaded-dispatcher))
  (stop-connection-threads dispatcher))

(defclass threaded-server-mixin ()
  ((scheduler :accessor get-scheduler :initarg :scheduler)
   (lock      :accessor get-lock      :initarg :lock))
  (:default-initargs
   :scheduler *scheduler*
   :lock (bt:make-lock))
  (:documentation
   "A mixin for a connection that holds a lock in actions that write to the output network
stream, and provides a second thread for scheduled activities (e.g., periodical
events)."))

(defmethod queue-frame :around ((server threaded-server-mixin) frame)
  (bt:with-lock-held ((get-lock server))
    (call-next-method)))

(defmethod cleanup-connection :after ((connection threaded-server-mixin) &optional error)
    (stop-scheduler-in-thread (get-scheduler connection)))

(defmethod http2/server::server-socket-stream (socket (dispatcher tls-dispatcher-mixin))
  "The cl-ssl server socket."
  (with-slots (certificate-file private-key-file) dispatcher
    (cl+ssl:make-ssl-server-stream
     (call-next-method)
     :certificate certificate-file
     :key private-key-file)))

"For a TLS server wrap the global context."
(defmethod http2/server::start-server-on-socket ((server tls-threaded-dispatcher) socket)
  (cl+ssl:ensure-initialized)
  (cl+ssl:with-global-context ((make-tls-context server) :auto-free-p t)
    (call-next-method)))

(define-condition not-http2-stream (serious-condition)
  ((tls-stream :accessor get-tls-stream :initarg :tls-stream)
   (alpn       :accessor get-alpn       :initarg :alpn))
  (:documentation
   "Signalled to decline handling of TLS stream as HTTP2 stream due to different ALPN.")
  (:report (lambda (condition stream)
             (format stream "The TLS stream ~A is not a HTTP2 stream (ALPN ~s)"
                     (get-tls-stream condition)
                     (get-alpn condition)))))

(defmethod get-peer-name ((object cl+ssl::ssl-stream))
  (get-peer-name (cl+ssl::ssl-stream-socket object)))

#+sbcl
(defmethod get-peer-name ((object sb-bsd-sockets:socket))
  (call-next-method)
;  (sb-bsd-sockets::socket-peerstring object)
  )

#+sbcl
(defmethod get-peer-name ((object sb-sys:fd-stream))
  (http2/tcpip:fd-to-ip (sb-sys::fd-stream-fd object)))

(defmethod get-peer-name ((object stream-based-connection-mixin))
  (get-peer-name (get-network-stream object)))
