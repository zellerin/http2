
(mgl-pax:define-package #:http2/buffer-pool
  (:use #:cl)
  (:import-from #:mgl-pax #:defsection #:section #:macro))

(mgl-pax:define-package :http2/hpack
    (:use :cl #:anaphora #:http2/utils #:http2/buffer-pool)
  (:import-from #:mgl-pax #:defsection #:glossary-term #:section
                #:define-glossary-term))

(mgl-pax:define-package :http2/core
    (:use :cl :http2/hpack :http2/utils #:http2/buffer-pool)
  (:import-from :anaphora #:awhen #:acond #:it)
  (:import-from #:mgl-pax #:defsection #:glossary-term #:section
                #:define-glossary-term)
  (:import-from :alexandria
                #:read-stream-content-into-string #:read-stream-content-into-byte-vector))

(in-package #:http2/utils)
(defsection @error-root ()
  (communication-error condition)
  (medium unspecified))

(define-condition communication-error (serious-condition)
  ((medium :accessor get-medium :initarg :medium
           :initform nil))
  (:documentation "Something happens that prevents communication from going on, unless handled."))
