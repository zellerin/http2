(in-package http2/tests/frames)

(fiasco:deftest push-promise-is-a-protocol-error/test ()
  "§8.4: a client that disabled push answers PUSH_PROMISE with a connection PROTOCOL_ERROR."
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-push-promise-frame (server-side stream server) '() 2)
      (handler-case (progn (pump server client) (fiasco:is nil))
        (connection-error (e)
          (fiasco:is (= http2/core::+protocol-error+ (http2/core::get-code e))))))))
