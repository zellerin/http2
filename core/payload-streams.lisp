(in-package http2/stream-overlay)

;;;; What does "stream" mean here?
;;;;
;;;; 1. we have TCP socket (usocket) and possibly stream as well
;;;; 2. over it we have TLS socket and TLS stream (cl+ssl)
;;;; -> network stream
;;;; 3. over it we run http connection with http streams
;;;; -> http2 stream
;;;; 4. over the http stream of type data we create a binary stream
;;;; -> payload stream
;;;; 5. possibly a stream that implemengts content-encoding
;;;; 6. and over it we have a flexi stream with charset encoding
;;;; -> transport stream
;;;;

(defsection @payload-streams-ref (:title "HTTP/2 streams as CL streams")
  "There is an abstraction implemented that allows to write data to HTTP/2 streams
as if it was a Common Lisp STREAM. The data written to the CL stream are encoded
to octets, then possibly compressed, and send out to the peer in data
frames. Closing the CL stream ends the HTTP/2 stream. Flushing or forcing CL
streams flushes the HTTP/2 stream.

The only - but significant - issue is that due to the nature of the protocol,
the rate of sending the data after initial burst is limited by how fast the
other side accepts it. If you send too much too fast, your endpoint thread might
block. This can impact negatively other streams (in multi-thread server) or even
other connections (in poll server). On client it is probably fine.

What you should do is to schedule further writes to the stream for later. Yes,
this complicates things, so you can also reset the stream if window is too
small (maybe better that impact other connections/streams)

The \"Look before you leap\" approach is to use AVAILABLE-WINDOW-SIZE before you
send. Note that the size is for octets, and compression as well as multibyte
character encoding may change the numbers.

The \"Easier to ask for forgiveness than permission\" approach is to handle the
WINDOW-IS-CLOSED condition.

It is also possible to treat HTTP/2 stream as an INPUT-STREAM. This will
definitively block, so use in a client when you wait for data from single
stream, but not for the server."
  (available-window-size function)
  (window-is-closed condition)
  (payload-output-stream class)
  (http2-stream-with-input-stream class))

(defmethod stream-element-type ((stream binary-stream)) '(unsigned-byte 8))


(defclass payload-stream (binary-stream)
  ((base-http2-stream :accessor get-base-http2-stream :initarg :base-http2-stream))
  (:documentation
   "Base class for a CL binary stream that is defined over http2 stream"))

(defclass payload-output-stream (payload-stream trivial-gray-streams:fundamental-binary-output-stream)
  (#+moved(output-buffer :accessor get-output-buffer))
#+nil  (:default-initargs :to-write 0 :to-store 0)
  (:documentation
   "Binary gray output stream build upon an HTTP/2 stream. It accepts new octets to
the output-buffer, until it is big enough to send the data as a data frame on
the underlying stream."))

(defmethod trivial-gray-streams:stream-write-byte ((stream payload-output-stream) byte)
  "Write an octet to the output buffer.

Special cases:

- Buffer is full -> warn and do nothing (FIXME: handle it somehow)
- Buffer contains more that max peer frame size octets -> send the data out "
  (write-octet-to-stream (get-base-http2-stream stream) byte))

(defmethod close ((stream payload-output-stream) &key &allow-other-keys)
  (flush-stream-buffer (get-base-http2-stream stream) t))

(defmethod trivial-gray-streams:stream-force-output ((stream payload-output-stream))
  (flush-stream-buffer (get-base-http2-stream stream) nil))

;; TODO: finish-output could wait for window updates arriving. Except afaics
;; noone forces the other side to keep window size unchanged over time...

(defun end-data (stream sequence start size)
  "Send data in OUTPUT-BUFFER and SIZE data from SEQUENCE starting at START in
  one data frame; mark them as sent.

Return new START."
  (with-slots (base-http2-stream) stream
    (with-slots (output-buffer) base-http2-stream
      (write-data-frame-multi base-http2-stream
                              (if (zerop (length output-buffer))
                                  (make-array size
                                              :displaced-to sequence
                                              :displaced-index-offset start
                                              :element-type '(unsigned-byte 8))
                                  (list output-buffer
                                        (make-array size
                                                    :displaced-to sequence
                                                    :displaced-index-offset start
                                                    :element-type '(unsigned-byte 8)))))
      (setf (fill-pointer output-buffer) 0)
      (incf start size))))

(defun wait-for-window-is-at-least-frame-size (connection http-stream)
  (loop for allowed-window = (available-window-size http-stream connection)
        for frame-size = (get-max-peer-frame-size connection)
        while (> frame-size allowed-window)
        do (read-frame connection)
        #+nil(loop until
                   (restart-case

                       (read-again ())))))

#+unused
(define-condition http2-write-data-stall (warning)
  ((sent :reader get-sent :initarg :sent)
   (data :reader get-data :initarg :data))
  (:documentation "Signalled when data are to be sent and there is not big enough window available
to sent. Tracks DATA to sent and number of octets actually SENT."))


(define-condition window-is-closed (condition)
  ((start :accessor get-start :initarg :start)
   (data  :accessor get-data  :initarg :data))
  (:report "Not all data could be sent to peer. Peer window too small."))

(defmethod print-object ((o window-is-closed) stream)
  (if *print-escape*
      (with-slots (start data) o
        (print-unreadable-object (o stream)
          (format o "at ~d of ~d" start (length data))))
      (call-next-method)))


(defmethod trivial-gray-streams:stream-write-sequence
    ((stream payload-output-stream) sequence start end &key)
  (write-sequence-to-stream (get-base-http2-stream stream) sequence start end))


(defclass http2-stream-with-input-stream ()
  ((payload-input-stream :accessor get-payload-input-stream :initarg :payload-input-stream)
   (charset              :accessor get-charset              :initarg :charset)
   (compression          :accessor get-compression          :initarg :compression))
  (:documentation "HTTP2 stream that passes all its DATA frames to PAYLOAD-INPUT-STREAM."))

(defclass payload-input-stream (payload-stream trivial-gray-streams:fundamental-binary-input-stream)
  ((index :accessor get-index :initarg :index)
   (data  :accessor get-data  :initarg :data
          :documentation
          "tlist of accepted frames"))
  (:default-initargs :index 0 :data (cons nil nil))
  (:documentation
   "Binary stream that reads data from the http stream.

It keeps data from last data frame in BUFFER, starting with INDEX."))

(defmethod initialize-instance :after ((stream payload-input-stream) &key base-http2-stream &allow-other-keys)
  (setf (get-payload-input-stream base-http2-stream) stream))

(defun empty-data-p (data)
  (null (car data)))

(defun push-frame (data frame)
  (let ((tail (cons frame nil)))
    (if (empty-data-p data)
        (setf (car data) tail)
        (setf (cddr data) tail))
    (setf (cdr data) tail))
  data)

(defun pop-frame (data)
  (pop (car data)))

(defmethod apply-data-frame ((stream http2-stream-with-input-stream) frame-data start end)
  (push-frame (get-data (get-payload-input-stream stream))
              (subseq  frame-data start end)))

;;;; TODO: is this still used? Does not work with poll server.
(defmethod trivial-gray-streams:stream-listen ((stream payload-input-stream))
  (with-slots (base-http2-stream index data to-store to-provide) stream
    (with-slots (connection state) base-http2-stream
      (with-slots (network-stream) connection
        (force-output network-stream)
        (or (caar data)
            ;; we assume we would not get just part of the frame.
            (loop while (listen network-stream)
                  do (read-frame connection)
                  when (member state '(http2/core::closed http2/core::half-closed/remote))
                    do (return nil)
                  when (caar data) do (return t)))))))

(defmethod trivial-gray-streams:stream-read-byte ((stream payload-input-stream))
  (with-slots (base-http2-stream index data to-store to-provide) stream
    (with-slots (connection state) base-http2-stream
      (with-slots (network-stream) connection
          (force-output network-stream)
        (loop for buffer = (caar data)
              ;; read till either we have the buffer or stream is closed
              until (or buffer (member state '(closed half-closed/remote)))
              do
                 ;; read-frame -> push frame to the data or close the buffer
                 (if (listen network-stream)
                     (read-frame connection)
                     (sleep 0.1))
              finally
                 (return
                   (if (and (null buffer) (member state '(closed half-closed/remote))) :eof
                       (prog1 (aref buffer index)
                         (when (= (incf index) (length (caar data)))
                           (pop-frame data)
                           (write-window-update-frame connection index)
                           (write-window-update-frame base-http2-stream index)
                           (setf index 0))))))))))

(defmethod close ((stream payload-input-stream) &key &allow-other-keys)
  ;; do nothing
  )

(defvar *charset-names*
  '(("UTF-8" . :utf-8))
  "Translation table from header charset names to FLEXI-STREAM keywords.")

(defvar *default-encoding* nil
  "Character encoding to be used when not recognized from headers. Default is nil
- binary.")

(defvar *default-text-encoding* :utf8
  "Character encoding for text/ content to be used when not recognized from headers.")

(defun extract-charset-from-content-type (content-type)
  "Guess charset from the content type. NIL for binary data."
  (acond
    ((null content-type)
     (warn "No content type specified, using ~a" *default-encoding*)
     *default-encoding*)
    ((search #1="charset=" content-type)
     (let ((header-charset (subseq content-type (+ (length #1#) it))))
       (or (cdr (assoc header-charset *charset-names* :test 'string-equal))
           (warn "Unrecognized charset ~s, using default ~a" header-charset
                 *default-text-encoding*)
           *default-text-encoding*)))
    ((alexandria:starts-with-subseq "text/" content-type)
     (warn "Text without specified encoding, guessing utf-8")
     *default-text-encoding*)
    ((alexandria:starts-with-subseq "binary/" content-type) nil)
    ;; see RFC8259. Note that there should not be charset in json CT
    ((string-equal content-type "application/json") :utf-8)
    (t (warn "Content-type ~s not known to be text nor binary. Using default ~a"
             content-type *default-encoding*)
       *default-encoding*)))

(defun make-transport-output-stream-from-stream (raw-stream charset gzip)
  "An OUTPUT-STREAM built atop RAW STREAM with added charset and possibly
compression."
  (let* ((transport raw-stream))
    (when gzip
      (setf transport (gzip-stream:make-gzip-output-stream transport)))
    (awhen charset
      (setf transport
            (flexi-streams:make-flexi-stream
             transport
             :external-format it)))
    transport))

(defun make-transport-output-stream (raw-stream charset gzip)
  "An OUTPUT-STREAM built atop RAW STREAM with added text to binary encoding using
charset (as understood by flexi-streams) and possibly gzip compression."
  (make-transport-output-stream-from-stream
   (make-instance 'payload-output-stream :base-http2-stream raw-stream)
   charset gzip))

(defun make-transport-input-stream-from-stream (raw-stream charset encoded)
  "INPUT-STREAM built atop RAW-STREAM.

Guess encoding and need to gunzip from headers:
- apply zip decompression content-encoding is gzip (FIXME: also compression)
- use charset if understood in content-type
- otherwise guess whether text (use UTF-8) or binary."
  (let* ((transport raw-stream))
    (when encoded
      (setf transport (gzip-stream:make-gzip-input-stream transport)))
    (awhen charset
      (setf transport
            (flexi-streams:make-flexi-stream transport :external-format charset)))
    transport))

(defun make-transport-input-stream (raw-stream charset gzip)
  "INPUT-STREAM built atop RAW-STREAM.

Guess encoding and need to gunzip from headers:
- apply zip decompression if gzip is set
- if charset is not null, use it to convert to text."
  (make-transport-input-stream-from-stream
   (make-instance 'payload-input-stream :base-http2-stream raw-stream)
   charset gzip))

(defsection @data-classes (:title "Classes")
  (constant-output-stream class)
  (get-output-buffer generic-function))

(defclass constant-output-stream (trivial-gray-streams:fundamental-binary-output-stream binary-stream)
  ((output-buffer :accessor get-output-buffer))
  (:default-initargs :to-write 0 :to-store 0)
  (:documentation
   "Binary stream that accepts new octets to the output-buffer"))

(defsection @lisp-stream-emulation
    (:title "Emulate Lisp stream over frames")

  "TODO: sort docs below"
  (compile-payload-from-stream mgl-pax:macro) ; in stream-overlay.lisp
  (write-binary-payload function)
  (make-transport-output-stream function) ; in stream-overlay.lisp, fix export
  (multi-part-data-stream class)
  (http-stream-to-string function)
  (@accepting-data section))

(defmethod initialize-instance :after ((stream constant-output-stream) &key &allow-other-keys)
  (setf (get-output-buffer stream)
        (make-array 1024 :element-type '(unsigned-byte 8)
                         :fill-pointer 0 :adjustable t)))

(defmethod trivial-gray-streams:stream-write-byte ((stream constant-output-stream) byte)
  (with-slots (output-buffer) stream
    (vector-push-extend byte output-buffer)))


(defmacro compile-payload-from-stream ((stream-name charset gzip) &body body)
  "Run BODY with STREAM-NAME bound to a stream named STREAM-NAME. Return octets
that represent text written to that stream given specified CHARSET, possibly
compressed.

```cl-transcript
(http2/core:compile-payload-from-stream (foo :utf8 nil) (princ \"Hello😃\" foo))
=> #(72 101 108 108 111 240 159 152 131)
```
"
  `(let* ((transport (make-instance 'constant-output-stream))
          (base transport))
     (when ,gzip
       (setf transport (gzip-stream:make-gzip-output-stream transport)))
     (awhen ,charset
       (setf transport
             (flexi-streams:make-flexi-stream
              transport
              :external-format ,charset)))
     (with-open-stream (,stream-name transport)
       ,@body
       (get-output-buffer base))))
