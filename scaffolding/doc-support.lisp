(in-package http2/core)

(defsection @doc-graphs (:title "Graphs in documentation")
  "The codebase is not trivialy small. One way to make a bird eye view is packages and systems overview.

Actually, it also shows where there are mismatches between packages, systems and file tree.

This must be loaded manually outside of asdf, as it makes use of code not in repositories (DOT-STUFF)"
  (dot-stuff package)
  (update-graphs function)

"
- ![systems](../doc/systems.svg)
"
  )


(asdf:load-system "dot-stuff")

(defun draw-from-gv (source-path &optional
                                   (gv2 (namestring (make-pathname :type "gv2" :defaults source-path)))
                                   (svg (namestring (make-pathname :type "svg" :defaults source-path))))
  "Make formatted SVG graph from a gv file using the specified GVPR style file."
  (uiop:run-program (list "gvpr" "-c" "-o"
                          gv2
                          "-f" (namestring (asdf:system-relative-pathname "http2" "doc/style.gvpr"))
                          (namestring source-path)))
  (uiop:run-program (list "dot" "-Tsvg" "-o" svg gv2)))

(defun update-hierarchy-graphs ()
  "Draw several graphs for

"
  (labels ((doc-path (file-name)
             (asdf:system-relative-pathname "http2"
                                            (make-pathname :directory '(:relative "doc")
                                                           :name file-name
                                                           :type "gv")))
           (@ (file-name base-item stops)
               (draw-from-gv (dot-stuff:draw-classes (doc-path file-name)
                              (list base-item) stops))))
    (@ "stream-errors" 'http-stream-error '(serious-condition http2-condition error))
    (@ "communication-errors" 'communication-error
                              '(http2/core:connection-error error simple-warning warning standard-object serious-condition condition
                                simple-error simple-condition http2-condition http2/openssl:other-ssl-error end-of-file))
    (@ "connection-errors" 'connection-error
                           '(http2/core:connection-error error simple-warning warning standard-object serious-condition condition communication-error
                             simple-error simple-condition http2-condition http2/openssl:other-ssl-error end-of-file)
)
    (@ "connection-classes" 'http2-connection '(http2/core:flow-control-mixin standard-object))
    (@ "stream-classes" 'http2-stream '(http2/core:flow-control-mixin standard-object))
    (@ "dispatchers" 'http2/server:tls-single-client-dispatcher '(http2/core:flow-control-mixin standard-object))

    (draw-from-gv (dot-stuff:draw-system-deps (doc-path "systems") '("http2") nil))
    (draw-from-gv (dot-stuff:draw-package-deps (doc-path "packages") '(http2)))))

(update-hierarchy-graphs)
