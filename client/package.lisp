(mgl-pax:define-package #:http2/client
    (:use #:cl #:http2/core #:http2/stream-overlay #:alexandria
          #:http2/utils #:mgl-pax #:dref)
  (:import-from #:anaphora #:acond #:aif #:it)
  (:documentation "HTTP/2 client functions, in particular, RETRIEVE-URL."))
