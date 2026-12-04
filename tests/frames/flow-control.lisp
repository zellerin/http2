(in-package http2/tests/frames)

(defconstant +max-window+ (1- (expt 2 31)))

(fiasco:deftest initial-window-size-adjusts-streams/test ()
  "§6.9.2: a SETTINGS_INITIAL_WINDOW_SIZE change applies its delta to open streams."
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-settings-frame server '((:initial-window-size . 100)))
      (pump server client)
      (fiasco:is (= 100 (get-peer-window-size stream)))
      (write-settings-frame server '((:initial-window-size . 200)))
      (pump server client)
      (fiasco:is (= 200 (get-peer-window-size stream))))))

(fiasco:deftest initial-window-size-overflow/test ()
  "§6.9.2: a change that pushes a stream window past 2^31-1 is a connection error."
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-window-update-frame (server-side stream server) (- +max-window+ 65535))
      (pump server client)
      (write-settings-frame server '((:initial-window-size . 65536)))
      (fiasco:signals http2/core::window-overflow (pump server client)))))

(fiasco:deftest initial-window-size-too-large/test ()
  "§6.5.2: SETTINGS_INITIAL_WINDOW_SIZE above 2^31-1 is a FLOW_CONTROL_ERROR."
  (multiple-value-bind (client server) (make-pair)
    (write-settings-frame server `((:initial-window-size . ,(1+ +max-window+))))
    (handler-case (progn (pump server client) (fiasco:is nil))
      (connection-error (e)
        (fiasco:is (= http2/core::+flow-control-error+ (http2/core::get-code e)))))))

(fiasco:deftest window-update-overflow/test ()
  "§6.9.1: WINDOW_UPDATE past 2^31-1 is a connection error on stream 0, else a stream error."
  (multiple-value-bind (client server) (make-pair)
    (write-window-update-frame server +max-window+)
    (fiasco:signals http2/core::window-overflow (pump server client)))
  (multiple-value-bind (client server) (make-pair)
    (let ((stream (open-request client)))
      (pump client server)
      (write-window-update-frame (server-side stream server) +max-window+)
      (fiasco:signals http2/core::stream-window-overflow (pump server client)))))
