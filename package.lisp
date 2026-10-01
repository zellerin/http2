;;;; Copyright 2022-2025 by Tomáš Zellerin

#+nil(mgl-pax:define-package #:http2/cl+ssl
    (:use #:cl #:http2/core #:cl+ssl #:mgl-pax #:http2/openssl))

#+bil(mgl-pax:define-package #:http2/server/poll
    (:use #:cl #:cffi #:http2/server/shared #:http2/openssl
          #:http2/core))

#+bil(mgl-pax:define-package #:http2/server/threaded
  (:use #:cl #:cl+ssl #:http2/cl+ssl #:http2/server/shared #:http2/server/poll
        #:http2/openssl
        #:http2/core))

#+nil(mgl-pax:define-package #:http2/server
    (:use #:cl #:cffi #:http2/server/shared #:http2/server/poll #:http2/server/threaded
          #:http2/core)
  (:export #:start #:kill-server #:define-exact-handler #:handler #:http-stream-to-string)
  (:nicknames #:http2/server/cffi))

(mgl-pax:define-package #:http2
    (:use #:cl #:mgl-pax #:http2/server #:http2/client))
