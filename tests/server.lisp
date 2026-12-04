(mgl-pax:define-package #:http2/tests/server
  (:use #:cl #:fiasco #:http2/server #:http2/utils
        #:mgl-pax #:cffi #:http2/tcpip))

(in-package #:http2/tests/server)

(defsuite
    (http2/tests/server :bind-to-package #:http2/tests/server
                 :in http2/tests::http2/tests))


(deftest test-tls-flags ()
  "Test that TLS flag is correctly set."
  (fiasco:is (http2/server::get-tls (make-instance 'tls-threaded-dispatcher)))
  (fiasco:is (null (http2/server::get-tls (make-instance 'threaded-dispatcher)))))

(defun wait-until (predicate &key (timeout 5))
  (loop with deadline = (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second))
        until (funcall predicate)
        while (< (get-internal-real-time) deadline)
        do (sleep 0.01))
  (funcall predicate))

(defun connection-threads ()
  (remove "HTTP2 server thread for connection" (bt:all-threads)
          :key #'bt:thread-name :test-not #'equal))

(deftest stop-ends-connection-threads ()
  "STOP of a threaded server ends the threads of the connections it accepted."
  (multiple-value-bind (server url)
      (start 0 :host "127.0.0.1" :dispatcher 'http2/server::detached-threaded-dispatcher)
    (let ((before (connection-threads))
          (client nil))
      (unwind-protect
           (progn
             ;; Never sends the preface: the connection thread blocks in a read.
             (setf client (usocket:socket-connect "127.0.0.1" (puri:uri-port url)
                                                  :element-type '(unsigned-byte 8)))
             (is (wait-until (lambda () (set-difference (connection-threads) before))))
             (stop server)
             (is (null (set-difference (connection-threads) before))))
        (when client (usocket:socket-close client))
        (when (member server http2/server::*servers*) (stop server))))))
