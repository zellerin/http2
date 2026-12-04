(cl:in-package :http2/tests)

(mgl-pax:define-package #:http2/tests/utils
  (:use #:cl #:fiasco #:http2/utils #:mgl-pax))

(in-package #:http2/tests/utils)

(defsection @overview (:title "Test utilities")
  "Test utility functions defined in utils.lisp."
  (aref/wide/test function))

(defsuite
    (http2/tests/utils :bind-to-package #:http2/tests/utils
                       :in http2/tests::http2/tests))

(deftest stream-slot-types ()
  "Stream slot values are of the declared types, which CCL checks."
  (let ((stream (make-instance 'http2/client:vanilla-client-stream
                               :connection (make-instance 'http2/tests/support:dummy-connection)
                               :stream-id 33)))
    (is (null (http2/core::get-path stream)))
    (setf (http2/core::get-path stream) "/later")
    (is (equal "/later" (http2/core::get-path stream))))
  (dolist (state '(http2/core::idle open http2/core::closed
                   http2/core::half-closed/local http2/core::half-closed/remote
                   http2/core::reserved/local http2/core::reserved/remote))
    (is (typep state 'http2-stream-state))))

(deftest aref/wide/test ()
  "AREF/WIDE extracts expected data."
  (let ((seq #(1 2 3 4 5 6)))
    (is (= 1 (aref/wide seq 0 1)))
    (is (= #x102) (aref/wide seq 0 2))
    (is (= #x102030) (aref/wide seq 0 4))))

(deftest explicit-tls-files-are-kept ()
  "Certificate and key files given as initargs are not replaced by HOSTNAME's."
  (let ((context (make-instance 'http2/core::easy-certificated-context-mixin
                                :certificate-file "/certs/explicit.pem"
                                :private-key-file "/certs/explicit.key")))
    (is (equal "/certs/explicit.pem" (slot-value context 'http2/core::certificate-file)))
    (is (equal "/certs/explicit.key" (slot-value context 'http2/core::private-key-file)))))
