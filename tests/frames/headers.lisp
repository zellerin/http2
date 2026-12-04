(in-package http2/tests/frames)

(defvar *custom-headers-code*
  (vector-from-hex-text
   "400a637573746f6d2d6b65790d637573746f6d2d686561646572"))

(defun write-header-split (stream data splits &rest args)
  "Write headers in DATA in one header and several continuation frames to STREAM.

SPLITS sets where the data are split.
"
  (loop for (from to) on (append (list 0) splits)
        for fn = 'write-headers-frame then 'write-continuation-frame
        do
           (apply fn stream (subseq data from to) :end-headers (null to) args)))

(fiasco:deftest write-headers-frame/test ()
  (handler-bind ((http2/core::no-new-header-action 'muffle-warning))
    (test-write-parse-fn #'write-headers-frame
                         '(:HEADERs (("custom-key" . "custom-header")))
                         #(0 0 26 1 0 0 0 0 42 64 10 99 117 115 116 111 109 45
                           107 101 121 13 99 117 115 116 111 109 45 104 101 97
                           100 101 114)
                         *custom-headers-code*)

    (test-write-parse-fn #'write-headers-frame
                         '(:HEADERs (("custom-key" . "custom-header")))
                         (make-initialized-octet-buffer
                          #(0 0 26 1 4 0 0 0 42 64 10 99 117 115 116 111 109 45
                            107 101 121 13 99 117 115 116 111 109 45 104 101 97
                            100 101 114))
                         *custom-headers-code*
                         :end-headers t)

    (test-write-parse-fn #'write-headers-frame
                         '(:HEADERs (("custom-key" . "custom-header")))
                         #(0 0 31 1 13 0 0 0 42 4 64 10 99 117 115 116 111 109 45
                           107 101 121 13 99 117 115 116 111 109 45 104 101 97
                           100 101 114 1 2 3 4)
                         *custom-headers-code*
                         :end-headers t
                         :end-stream t
                         :padded (make-initialized-octet-buffer #(1 2 3 4)))

    (test-write-parse-fn #'write-headers-frame
                         '(:HEADERs (("custom-key" . "custom-header")))
                         #(0 0 36 1 45 0 0 0 42 4 0 0 0 12 27 64 10 99 117 115
                           116 111 109 45 107 101 121 13 99 117 115 116 111 109
                           45 104 101 97 100 101 114 1 2 3 4)
                         *custom-headers-code*
                         :end-headers t
                         :end-stream t
                         :padded (make-initialized-octet-buffer #(1 2 3 4))
                         :priority (make-priority :exclusive nil :stream-dependency 12
                                                  :weight 27))))

(fiasco:deftest write-priority-frame/test ()
  (test-write-parse-fn #'write-priority-frame
                       nil
                       #(0 0 5 2 0 0 0 0 42 0 0 0 12 27)
                       (make-priority :exclusive nil :stream-dependency 12
                                                :weight 27)))

(fiasco:deftest continuation-frames/test ()
  "Split the headers in several ways."
  (flet ((@ (split data)
             (test-write-parse-fn #'write-header-split
              '(:headers (("custom-key" . "custom-header")))
              data
              *custom-headers-code* split)))
    (@ nil #(0 0 26 1 4 0 0 0 42 64 10 99 117 115 116 111 109 45 107 101 121 13
             99 117 115 116 111 109 45 104 101 97 100 101 114))
    (@ '(4)
        #(0 0 4 1 0 0 0 0 42 64 10 99 117 0 0 22 9 4 0 0 0 42
          115 116 111 109 45 107 101 121 13 99 117 115 116 111
          109 45 104 101 97 100 101 114))
    (@ '(0)
        #(0 0 0 1 0 0 0 0 42 0 0 26 9 4 0 0 0 42 64 10 99 117
          115 116 111 109 45 107 101 121 13 99 117 115 116 111
          109 45 104 101 97 100 101 114))
    (@ '(0 0)
        #(0 0 0 1 0 0 0 0 42 0 0 0 9 0 0 0 0 42 0 0 26 9 4 0 0 0
          42 64 10 99 117 115 116 111 109 45 107 101 121 13 99
          117 115 116 111 109 45 104 101 97 100 101 114))))


(in-package #:http2/tests/headers)

(defsection @overview ()
  "Test handling of hpack errors and well-known bad situations in headers code.")

(defsuite
    (http2/tests/headers :bind-to-package #:http2/tests/headers
                       :in http2/tests::http2/tests))

(deftest zero-index ()
  "Test that zero-entry index gives proper error"
  (signals http2/core::decompression-failed
    (http2/tests/support:with-dummy-stream (dummy) (http2/core::read-and-add-headers #(128) dummy 0 1 0 0))))

(deftest long-header-value ()
  "A field longer than 4 KiB decodes (some sites send such link/CSP fields)."
  (http2/tests/support:with-dummy-stream (dummy)
    (let* ((value (make-string 7000 :initial-element #\a))
           (block (http2/hpack::compile-headers `(("link" ,value)) nil)))
      (http2/core::read-and-add-headers block dummy 0 (length block) 4 0)
      (is (equal value (cdr (assoc "link" (http2/core::get-headers dummy)
                                   :test #'equal)))))))

(deftest header-size-limit-is-per-header-block ()
  "Each header block gets the whole *MAX-HEADERS-SIZE* (RFC 9113 §6.5.2)."
  (let ((http2/core::*max-headers-size* 300))
    (http2/tests/support:with-dummy-stream (dummy)
      (let ((block (http2/hpack::compile-headers
                    `(("link" ,(make-string 150 :initial-element #\l))) nil)))
        (http2/core::read-and-add-headers block dummy 0 (length block) 4 0)
        (http2/core::read-and-add-headers block dummy 0 (length block) 4 0)
        (is (= 2 (count "link" (http2/core::get-headers dummy)
                        :key #'car :test #'equal)))))))

(deftest header-count-limit ()
  "*MAX-HEADERS-COUNT* works from the first header."
  (let ((http2/core::*max-headers-count* 2))
    (http2/tests/support:with-dummy-stream (dummy)
      (let ((block (http2/hpack::compile-headers '(("a" "1") ("b" "2")) nil)))
        (http2/core::read-and-add-headers block dummy 0 (length block) 4 0)
        (is (= 2 (length (http2/core::get-headers dummy))))))))

(deftest authority ()
  "Header name from indexed without value gives an error. "
  (signals http2/core::decompression-failed
    (http2/tests/support:with-dummy-stream (dummy) (http2/core::read-and-add-headers #(129) dummy 0 1 0 0))))

(deftest bad-header ()
  "Header name from indexed without value gives an error. "
  (signals http2/core::http-stream-error
    (http2/tests/support:with-dummy-stream (dummy)
      (let ((bad-header (http2/hpack::compile-headers '(("Foo" "bar")) nil)))
        (http2/core::read-and-add-headers bad-header
                                          dummy 0 (length bad-header) 0 0)))))
