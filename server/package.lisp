(mgl-pax:define-package #:http2/server
  (:use #:cl #:http2/core #:mgl-pax #:http2/stream-overlay #:http2/utils
        #:http2/openssl #:dref #:cffi
        #:http2/tcpip #:http2/scheduler)
  (:nicknames #:http2/server/shared #:http2/server/poll #:http2/server/threaded)
  (:documentation
   "Contains

- Functions to start and stop of a HTTP/2 servers,
- implementations of the servers (threaded and polled version), HTTP2 server connections and HTTP2 streams,
- macros to define content for the served pages."))
