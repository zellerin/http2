(in-package :http2)

(defsection @overview (:title "Overview")
  "This is an HTTP/2 implementation in Common Lisp. It provides both high-level
interface as well as components to build an optimized tools for specific use cases.

For quick start, quickload [HTTP2][asdf:system] and see @TUTORIALS that show how to use a
simple client to fetch a resource or how to start the server and serve some
content.

For more documentation consult @REFERENCE.")

(defsection @index
    (:title "HTTP2 in Common Lisp")
  (@overview section)
  (@tutorials section)
  (@reference section)
  (@implementation section))

(defsection @tutorials (:title "Tutorials")
  (http2/client::@client-tutorials section)
  (@server-tutorials section))

(defsection @server-tutorials (:title "Server tutorials")
  "Server related interfaces are exported from the HTTP2/SERVER package and are
part of the HTTP2/SERVER system. This system is also loaded when HTTP2 is loaded."
  (http2/server::@server-start-stop section)
  (http2/server::@server-content section)
  (http2/server::@request-details section)
  (http2/server::@certificates section))

(defsection @reference (:title "Reference documentation")
  "This is part of the HTTP/2 documentation that provides reference
documentation. See also @OVERVIEW and @TUTORIALS."
  (@systems-and-packages section)
  (http2/client::@client-api section)
  (http2/server::@server-reference section)
  (http2/core::@errors section)
  (http2/stream-overlay::@payload-streams-ref section))

(defsection @systems-and-packages (:title "Systems and packages")
  "The library is split to several subsystems. Most of them depend on other
quicklisp-loadable components, see the graph.

![systems](./systems.svg)"
  (http2 asdf:system)
  (http2/server asdf:system)
  (http2/client asdf:system)
  (http2/server/demo asdf:system)
  (http2/server package)
  (http2/client package)
  (http2/core package))

(defsection @implementation
    (:title "Implementation details (not part of API)")

  "Here are some notes that try to explain how are things implemented. If this is
out of sync or if it does not make sense at all, fixing it is not a hight
priority, and definitely not a blocker."
  (http2/core::@implementation/overview section)
  (http2/hpack::@hpack-api section)
  (http2/core::@data section)
  (http2/server/poll::@async-server section))

(defsection @test
    ()
  (foobar foobar))

(defun pages ()
  (let ((uri-fn (make-git-source-uri-fn "http2" "https://github.com/zellerin/http2"
                                        :git-version "89930374c788b2090f6d489e1d56d4641341b3bb")))
    `((:source-uri-fn ,uri-fn :uri-fragment "http2.html")
      (:objects (, @reference)
       :source-uri-fn ,uri-fn
       :uri-fragment "reference.html")
      (:objects (, @implementation)
       :source-uri-fn ,uri-fn)
      (:objects (,http2/server::@server-reference)
       :source-uri-fn ,uri-fn)
      (:source-uri-fn ,uri-fn
       :uri-fragment "internals.html"
       :objects (,http2/core::@doc-graphs)))))

(defun make-release-documentation ()
  "Make package documentation for the release:

- HTML documentation files,
- README to be distributed with the package"
  (let ((*default-pathname-defaults* (asdf:system-relative-pathname "http2" "doc/")))
    (mgl-pax:update-asdf-system-readmes @overview "http2")
    (mgl-pax:update-asdf-system-html-docs (list @index  http2/core::@doc-graphs) "http2" :pages (pages))))
