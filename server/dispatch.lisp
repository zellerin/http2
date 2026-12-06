;;;; Copyright 2022-2026 by Tomáš Zellerin

(in-package :http2/server/shared)


(defsection @server-content (:title "Define content for HTTP/2 server")
  (foo-example (include (:start (dref-ext:make-source-location get-tls)
                         :end (dref-ext:source-location-p get-tls))
                        :header-nl "```"
                        :footer-nl "```"))

  "Server should send a response to the client eventually. While some servers may
send something earlier, the latest point is when the client closes the stream
from its side. This invokes PEER-ENDS-HTTP-STREAM generic function.

VANILLA-SERVER-STREAM uses a global list of pairs (path [HANDLER][TYPE]) that
define what handler is to be run for which prefix. Actually, there are two such
lists, one for exact match of the path and another for prefix match.
If none of the handlers matches, *DEFAULT-HANDLER* is invoked to send 404.

The handlers can also be defined per connection, see @ROUTING-IN-CONNECTION, but
this is less frequent.

So, to serve something else than 404, you need to define handlers for specific
paths. Simple handler definition can look like

```
(define-exact-handler \"/hello-world\"
  (handler (foo :utf-8 nil)
    (with-open-stream (foo foo)
      (send-headers
       '((:status \"200\")
         (\"content-type\" \"text/html; charset=utf-8\")))
      (format foo \"Hello World, this is random: ~a\" (random 10)))))
```

This defines a handler on \"/hello-world\" path that sends reasonable headers,
writes some text to the stream and closes the stream (via WITH-OPEN-STREAM). The
text written is passed to the client as data (body).

In general, the handlers are both created and assigned to a path with using
DEFINE-PREFIX-HANDLER or DEFINE-EXACT-HANDLER, and are functions typically
created by HANDLER macro, or (in simple cases) by REDIRECT-HANDLER or
SEND-TEXT-HANDLER functions."
  (handler type)
  (handler macro)
  (*default-handler* (variable page-not-found)))

(defsection @handlers (:title "Define handler")
  "See tutorial @SERVER-CONTENT for the overview."
  (define-prefix-handler macro)
  (define-exact-handler macro)
  (constant-handler macro)
  (redirect-handler function)
  (send-text-handler function))

(defsection @routing-in-connection (:title "Routing in connection")
  "The global routing tables can be overridden in the connection."
  "VANILLA-SERVER-CONNECTION inherits ROUTING-MIXIN that collects a list of
pairs (path handler) that define what handler is supposed to be run for which
prefix.  Actually, there are two such lists, one for exact match of the path and
another for prefix match.")

(defsection @send-response (:title "Send response")
  "Customized handlers need to actually prepare and send the response. Response
usually has some body and headers, and also can end badly and close either the
stream or even the connection.

In most cases, body is sent by writing to the stream provided by the
handler."
  ;; FIXME: move detail to the PAYLOAD-STREAM
  (send-headers function)
  (send-goaway function))


(defsection @request-details
    (:title "Getting request details")
  "Sometimes you need to get some data from the request.

These data can be carried by querying the HTTP/2 stream object involved. If you
define handlers by HANDLER macro, it is available in a lexically bound \\STREAM
variable.

```
(define-exact-handler \"/body\"
  (handler (foo :utf-8 nil)
    (with-open-stream (foo foo)
      (send-headers
       '((:status \"200\")
         (\"content-type\" \"text; charset=utf-8\")))
      (format foo \"Hello World, this is a ~s request.~3%content~%~s~3%headers~%~s~%~3%body~%~s~%\"
         (http2/core::get-method stream)
         (http-stream-to-string stream)
         (http2/core::get-headers stream)
         (http2/core::get-body stream)))))
```

"
  (@request-body section))

(defsection @request-details-reference (:title "Access request parameter")
  "Here are listed function that allow to access request parameters."
  (get-path generic-function)
  (get-headers (method (HTTP2/core::header-collecting-mixin)))
  (get-method (method (http2-stream)))
  (get-scheme (method (http2-stream)))
  (get-authority (method (http2-stream)))
  (get-body (method (body-collecting-mixin)))
  (http-stream-to-string function)
  (fallback-all-is-ascii class))

(defsection @request-body
    (:title "Body of the request")
  "Sometimes there is a body in the client request.

When sending a such a request, you can use CONTENT parameter of the
HTTP2/CLIENT:RETRIEVE-URL, together with CONTENT-TYPE.

```
 (http2/client:retrieve-url \"https://localhost:8080/body\" :content \"Hello\")
 (http2/client:retrieve-url \"https://localhost:8080/body\"
       :content #(1 2 3) :content-type \"application/octet-stream\")
```

When you write a handler for such a request, you should know if you want binary
or text data. The vanilla class for the server streams looks at the headers, and
if they look like UTF-8 (as per IS-UTF8-P), it processes the data as text, if
not, they are collected as binary vector.

When your client systematically send headers that do not make it TEXT and you
want to read text, as last resort change class of your streams to include
FALLBACK-ALL-IS-ASCII (or improve IS-UTF8-P, or add some other decoding function).

If you do not want to see text at all, change class to \\NOT include
UTF8-PARSER-MIXIN or any other conversion mixin.")

(defun send-goaway (code debug-data)
  "Start closing connection, sending CODE and DEBUG-DATA in the go-away frame to
peer. Must be called from inside of HANDLER macro."
  (declare (ignore code debug-data))
  (error "SEND-GOAWAY must be used inside HANDLER macro."))

(defclass routing-mixin ()
  ((exact-handlers  :accessor get-exact-handlers  :initarg :exact-handlers)
   (prefix-handlers :accessor get-prefix-handlers :initarg :prefix-handlers))
  (:default-initargs :exact-handlers nil :prefix-handlers nil)
  (:documentation
   "Defined two sets of handlers, exact and prefix, for the dispatcher. Appropriate
handler is run to process the request when peer closes the http2 stream. The exact handler must match fully the path (so not the query), prefix handlers matches when the path starts with the prefix.

Protocol and domain are not checked. The behaviour is implemented in the
appropriate PEER-ENDS-HTTP-STREAM method."))

(eval-when (:compile-toplevel :load-toplevel)
  (defun define-some-handler (target prefix fn)
    `(setf ,target
           (acons ,prefix ,fn
                  (remove ,prefix ,target :key 'car :test 'equal)))))

(deftype handler ()
  "Function of two arguments, CONNECTION and HTTP2-STREAM, that generates a response to
the http request. Typically, it reads the HTTP2-STREAM object to find out
details about the request and sends headers and data of the response. The main
challenge is to ensure that the window size of the connection and stream is
respected for longer responses."
  `(function (connection http2-stream)))

(defmacro handler ((flexi-stream-name charset gzip) &body body)
  "Return a HANDLER type function.

It provides several distinct functionalities.

- Data conversion (gzip, character encodings)
- HTTP/2 window management.
- HTTP/2 frame management.

The defined handler, when called, runs BODY in a context where FLEXI-STREAM-NAME
is bound to an open flexi stream that can be written to (to write response). On
background, written text is converted from CHARSET to octets, possibly
compressed by GZIP and split into frames.

Writing to the stream may signal WINDOW-IS-CLOSED condition and then block if
the window is not large enough.

Data are cached to fill the frame unless FORCE-OUTPUT is used.

See HTTP2/STREAM-OVERLAY::@PAYLOAD-STREAMS-REF for implementation details.

In addition, two lexical functions are defined, SEND-HEADERS and SEND-GOAWAY.

The SEND-HEADERS sends the provided headers to the STREAM.

The SEND-GOAWAY sends go away frame to the client to close connection.

The handler body is responsible for closing the FLEXI-STREAM-NAME if the
response is actually to be sent and be done. Alternatively, it can possibly
FORCE-OUTPUT to send partial data and schedule sending more data for later."
  `(lambda (connection stream)
     (let ((,flexi-stream-name
             (make-transport-output-stream stream ,charset ,gzip)))
       (flet ((send-headers (&rest args)
                (apply #'send-headers stream args))
              (send-goaway (code debug-data)
                (write-goaway-frame connection
                                    0 code debug-data)
                (flush-http2-data connection)))
         (declare (ignorable #'send-goaway))
         ,@body))))

(defmacro constant-handler ((flexi-stream-name charset gzip headers) &body body)
  "Run BODY to print the output to FLEXI-STREAM-NAME in compile time. This
constant (static) page is served every time as-is."
  `(let ((headers ,headers)
         (res (compile-payload-from-stream (,flexi-stream-name ,charset ,gzip)
                                           ,@body)))
     (when ,gzip
       (setf headers (append headers '(("content-encoding" "gzip")))))
     (lambda (connection stream)
       (send-headers stream headers)
       (write-binary-payload connection stream res))))

(defmacro scheduling-handler ((flexi-stream-name encoding gzip) &body body)
  "Version of HANDLER that is to be used for scheduled (or otherwise processed in
another thread) responses:
- It makes accessible in BODY function SCHEDULE that takes two parameters, delay in miliseconds and action to run after delay. See event stream implementation in the example server for the possible usage."
  `(lambda (connection stream)
     (let ((,flexi-stream-name (make-transport-output-stream stream
                                                             ,encoding ,gzip)))
       (flet ((send-headers (&rest args)
                (apply #'send-headers stream args))
              (send-goaway (code debug-data)
                (write-goaway-frame connection 0 code debug-data)
                (flush-http2-data connection))
              (schedule (delay action)
                (schedule-task-wake-thread (get-scheduler connection) delay action
                                           'scheduling-handler)
                'send-delayed))
         (declare (ignorable #'send-goaway #'schedule))
         ,@body))))

(defmacro define-prefix-handler (prefix fn &optional connection)
  "Define function to run when peer closes http stream on CONNECTION (or any
server defined in future) if the path of the stream starts with PREFIX."
  (define-some-handler (if connection
                           `(get-prefix-handlers connection) '*prefix-handlers*)
    prefix fn))

(defmacro define-exact-handler (path fn &optional connection)
  "Define function to run when peer closes http stream on CONNECTION (or any
server defined in future) if the path of the stream is PATH."
  (define-some-handler (if connection
                           `(get-exact-handlers connection) '*exact-handlers*)
    path fn))

(defvar *prefix-handlers*
  nil
  "Alist of prefixes and functions of connection and stream to make http response.")

(defvar *exact-handlers*
  ()
  "Alist of paths and functions of connection and stream to make http response.")

(defun send-text-handler (text &key (content-type "text/html; charset=UTF-8")
                                 (gzip t)
                                 additional-headers)
  "A handler that returns TEXT as content of CONTENT-TYPE.

TEXT is evaluated when handler is defined, not when handler is invoked. For
content that can change on individual invocations write to the stream.

ADDITIONAL-HEADERS are sent along with :status and content-type
headers."
  (constant-handler (out :utf-8 gzip
                     `((:status "200") ("content-type" ,content-type)
                       ,@additional-headers))
    (princ text out)))

(defun redirect-handler (target &key (code "301") (content-type "text/html; charset=UTF-8") content)
  "A handler that emits redirect response with http status being CODE, and
optionally provides CONTENT with CONTENT-TYPE."
  (handler (out :utf-8 nil)
    (with-open-stream (out out)
      (send-headers `((:status ,code)
                      ("location" ,target)
                      ,@(when content `(("content-type" ,content-type))))
                    :end-stream (null content))
      (when content
        (princ content out)))))

(defclass vanilla-server-connection (server-http2-connection
                                     routing-mixin
                                     threaded-server-mixin
                                     stream-based-connection-mixin
                                     logging-connection-mixin)
  ()
  (:default-initargs :stream-class 'vanilla-server-stream)
  (:documentation
   "A server connection that spawns streams of VANILLA-SERVER-STREAM type when a
new stream is requested, allows scheduled or other asynchronous writes, and
optionally prints activities."))

(defclass vanilla-server-stream (server-stream routing-mixin vanilla-http2-stream
                                 fallback-all-is-ascii
                                 logging-stream-mixin)
  ()
  (:documentation
   "A server-side stream that can be used as a binary output stream, optionally
prints activities, and reads full body from client if clients sends one."))

(defvar *default-handler*
  (constant-handler (out :utf-8 nil `((:status "404")
                                      ("content-type" "text/html; charset=UTF-8")))
    (format out  "<h1>Not found</h1>"))
  "Handler used as last resort.")

(defun find-matching-handler (path connection)
  "Function that should prepare response for request on PATH in streams of given
CONNECTION."
  (or
   (cdr (assoc path
               (or (get-exact-handlers connection)
                   *exact-handlers*)
               :test (lambda (prefix path)
                             (let ((mismatch (mismatch prefix path)))
                               (or (null mismatch)
                                   (and (eql mismatch (position #\? path))
                                        (eql mismatch (length path))))))))
   (cdr (assoc path
               (or (get-prefix-handlers connection)
                   *prefix-handlers*)
               :test (lambda (prefix path)
                       (let ((mismatch (mismatch prefix path)))
                         (or (null mismatch) (equal mismatch (length path)))))))
   *default-handler*))

(defmethod peer-ends-http-stream ((stream routing-mixin))
  "Send appropriate payload, or an error page."
  (let ((connection (http2/core::get-connection stream)))
    (funcall (find-matching-handler (get-path stream) connection) connection stream)))

(defgeneric cleanup-connection (connection &optional error)
  (:method (connection &optional error)
    (declare (ignore error))
    nil)
  (:documentation
   "Called after connection is closed.

Specialized to clean up per-connection timers, and to log disconnect."))

(defgeneric setup-connection (connection)
  (:documentation "Called when connection is listening.

Specialized to log access.")
  (:method (connection) nil))

(defun process-server-stream (stream &key (connection-class 'vanilla-server-connection)
                                       connection)
  "Make a HTTP2 connection of CONNECTION-CLASS on the underlying STREAM (that is a
stream in Common Lisp sense, so either network stream or even standard io) and
read frames from it until END-OF-FILE (client closed the underlying stream - or
maybe we do) or GO-AWAY (client closes connection - or maybe we do) is
signalled."
  (let ((connection (or connection (make-instance connection-class))))
    (restart-case
        (handler-case
            (progn
              (setf (get-network-stream connection) stream)
              (setup-connection connection)
              (process-pending-frames connection nil #'parse-client-preface (length +client-preface-start+))
              (cleanup-connection connection))
          (end-of-file (e) (invoke-restart 'close-connection e))
          (communication-error (e) (invoke-restart 'close-connection e)))
      (close-connection (error)
        :report "Cleanly close current connection"
        :interactive (lambda () (list "Interactive restart"))
        (cleanup-connection connection error)))))

(defsection @dispatchers
    ()
  (detached-tls-single-client-dispatcher class)
  (detached-single-client-dispatcher class)
  (detached-tls-threaded-dispatcher class))

(defclass tls-single-client-dispatcher (tls-dispatcher-mixin single-client-dispatcher)
  ())

(defclass detached-tls-single-client-dispatcher (detached-server-mixin tls-single-client-dispatcher)
  ())


(defsection @server-start-stop (:title "Starting HTTP/2 server")
  "Start server on foreground with RUN, or on background with START. You can stop server on background with STOP.

This creates (as of this version) a multithreaded server that serves 404 Not
found responses on any request.

```
(http2/server:start 8443)
==> #<HTTP2/SERVER:DETACHED-TLS-THREADED-DISPATCHER HTTP/2 server on https://localhost:8443/>
==> #<PURI:URI https://localhost:8443/>
;; run curl -k https://localhost:8443/
127.0.0.1:58565 Connected, using VANILLA-SERVER-CONNECTION
127.0.0.1:58565 / [#1] - processing
```
")

(defsection @server-reference (:title "Server reference")
  (start function)
  (run function)
  (stop function)
  (setup-connection generic-function)
  (cleanup-connection generic-function))

(defsection @certificates (:title "TLS certificates")
  "HTTP/2 runs over TLS. By default (and this is most likely wrong, but simplifies
things), the server generates fresh certificates in /tmp.

This means that:
- server certificates will not be trusted, and
- malicious actor can make the server load anything is put there.

You can - you should - provide your own proper key/certificate pair either as
parameter to START, or to put them with a proper name to the proper location.

See START and HTTP2/UTILS::FIND-PRIVATE-KEY-FILE for details.")

(defvar *servers* nil
  "List of started servers")

(defun start (port &rest args &key
                                (host *vanilla-host*)
                                (dispatcher *vanilla-server-dispatcher*)
              &allow-other-keys)
  "Start a default HTTP/2 https server on PORT on background.

Returns two values with a detached (see below) dispatcher, which is default:

- Server instance (that is appropriate parameter for stop)
- base url of the server (most useful when PORT was 0 - any free port)

With a non-detached dispatcher the value is not specified.

DISPATCHER parameter sets the dispatcher to use for the server. Dispatchers
determine how are new requests handled. Presently there are several sets of
dispatchers defined, see @DISPATCHERS

HOST is used to bind appropriately the listening socket. Typically it would be
localhost or \"0.0.0.0\".

Detached variants run the server in a separate thread and returns immediately
after opening the socket.

Value of *VANILLA-SERVER-DISPATCHER* is not specified (set it if you care) but
should be presently best detached dispatcher.

PRIVATE-KEY-FILE and CERTIFICATE-FILE determine where to look for the
certificate and the private key. By default, HOSTNAME (defaulting to HOST) is
used to find the file in predefined locations (see HTTP2/UTILS::FIND-PRIVATE-KEY-FILE)
respective parameters try to locate the files."
  (declare (optimize debug safety (speed 0)))
  (multiple-value-bind (server socket)
      (apply #'create-server port dispatcher
             :host host
             args)
    (push server *servers*)
    (values server (url-from-socket socket host t))))

(defun run (port &rest pars &key certificate-file private-key-file)
  "Run a default HTTP/2 server on PORT on foreground.

The dispatcher type is not defined and can change in future. This is a thin
wrapper over START that cannot be customized."
  (declare (ignore certificate-file private-key-file))
  (apply 'start port :dispatcher 'tls-threaded-dispatcher pars))

(defun stop (&optional (server (car *servers*)) wait)
  "Stop a server and remove it from list of servers."
  (cond
    ((null server)
     (warn "No running server to stop"))
    (t
     (restart-case (stop-server server wait)
       (continue ()
         :report "Just remove server from list of running servers"
         :test (lambda (err) #+sbcl(typep err 'SB-THREAD:INTERRUPT-THREAD-ERROR)
                       #-sbcl t)))
     (setf *servers* (remove server *servers*))))
  server)

(defmethod stop-server ((dispatcher detached-server-mixin) wait)
  ;; TODO: does it work for non-sbcl lisps? As in "implementation-defined" note
  ;; in the doc of destroy-thread.
  (bordeaux-threads:destroy-thread  (get-thread dispatcher))
  (when wait (bordeaux-threads:join-thread   (get-thread dispatcher))))


(defsection @server-reference
    (:title "Server API reference")
  (@dispatchers section)
  (@handlers section)
  (@send-response section)
  (@request-details-reference section)
  (@logging section))

(defsection @dispatchers
    (:title "Server classes")
  "The server behaviour is defined by used dispatcher (server class). The class is
specified as a parameter to the START function."
  "The dispatcher should be a subclass of the BASE-DISPATCHER and can use predefined mixins to specify:

- How to handle multiple connections (THREADED-DISPATCHER, POLL-DISPATCHER-MIXIN, SINGLE-CLIENT-DISPATCHER)
- For threaded dispatcher to add TLS wrapping (TLS-DISPATCHER-MIXIN)
- To run the server in separate thread (DETACHED-SERVER-MIXIN).

Some predefined combinations are below."
  (poll-dispatcher class)
  (detached-poll-dispatcher class)
  (detached-tls-threaded-dispatcher class)
  (tls-threaded-dispatcher class)
  (tls-single-client-dispatcher class)
  (detached-tls-single-client-dispatcher class)
  (*vanilla-server-dispatcher* (variable nil))
  (@server-mixins section))

(defsection @server-mixins
    (:title "Server mixins and component classes")
  (base-dispatcher class)
  (threaded-dispatcher class)
  (poll-dispatcher-mixin class)
  (single-client-dispatcher class)
  (tls-dispatcher-mixin class)
  (detached-server-mixin class)
  (routing-mixin class))

"-  use polling interface that uses openssl directly,
- TLS-THREADED-DISPATCHER and DETACHED-TLS-THREADED-DISPATCHER use thread per connection and use CL+SSL,
- TLS-SINGLE-CLIENT-DISPATCHER and DETACHED-TLS-SINGLE-CLIENT-DISPATCHER handle one connection at time
  in a single thread using CL+SSL and is simplest of these.

There are also non-TLS variants of the -TLS- dispatchers to simplify finding errors."

;;;; TLS dispatcher
(defclass tls-dispatcher-mixin (certificate-h2-dispatcher)
  ()
  (:documentation
   "Specializes SERVER-SOCKET-STREAM to add TLS layer to the created sockets,
and START-SERVER-ON-SOCKET to use a context created by MAKE-HTTP2-TLS-CONTEXT."))

(defmethod get-tls  ((dispatcher tls-dispatcher-mixin)) t)
