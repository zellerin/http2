(in-package http2/pool-class)

(defsection @pooled-class (:title "Class instance pooling")
  "In some use cases, the class allocation (let us say for a thread for the
specific discussion) is the most time consuming
activity. Then, instance pooling can help: unused instances are not left for GC
to collect, but put to a pool and ALLOCATE-INSTANCE allocates from this pool, when available.

Now the pool can be global per class - but this is not thread safe. Or it can be
local per a dispatcher or a connection, assuming that the dispatcher/connection
always create the thread of same class."

)

(defsection @pool (:title "A pool")
  "Pool is defined abstractly, by creation function and add and get functions."
  (pool type)
  (make-pool function)
  (maybe-add-to-pool function)
  (get-from-pool function))

(deftype pool (&optional size)
  "A pool of objects. It may have fixed SIZE."
  `(array t (,size)))

(defun make-pool (&optional (size 10))
  "Make a pool of given SIZE."
  (make-array size :fill-pointer 0))

(defun maybe-add-to-pool (pool item)
  "Add ITEM to the POOL if there is some space in it."
  (unless (= (length pool) (array-dimension pool 0))
    (vector-push item pool))
  pool)

(defun get-from-pool (pool)
  "Get an item from the POOL, or return nil"
  (unless (zerop (fill-pointer pool))
    (vector-pop pool)))

(defclass pooled-thread-metaclass (standard-class)
  ()
  (:documentation
   "Specializes ALLOCATE-INSTANCE to reuse old freed instances of the class from a pool."))

(defclass thread-pooling-mixin ()
  ((thread-pool :accessor get-thread-pool
                :initarg :thread-pool
                :type pool
                :documentation "Instances of the class to be recycled."))
  (:documentation "Keep a list of recycled objects.")
  (:default-initargs :thread-pool (make-pool)))

(closer-mop:defmethod closer-mop:validate-superclass ((class pooled-thread-metaclass) (superclass standard-class))
  t)

(defmethod allocate-instance ((class pooled-thread-metaclass) &key connection)
  (check-type connection (or thread-pooling-mixin null)
              "connection with THREAD-POOLING-MIXIN.")
  (or
   (when connection ;; For a prototype, CONNECTION may be null
     (with-slots (thread-pool) connection
       (get-from-pool thread-pool)))
   (call-next-method)))

(defun free-instance (instance)
  (maybe-add-to-pool (get-thread-pool (http2/core::get-connection instance))
                      instance))

;; Test
(defclass test-pooled-thread (http2/core::http2-stream-minimal)
  ()
  (:metaclass pooled-thread-metaclass))

(defun pool-test ()
  (let ((connection (make-instance 'thread-pooling-mixin)))
    (dotimes (i 50)
      (let ((object (make-instance 'test-pooled-thread :connection connection
                                                       :stream-id i)))
        (describe object)
        (free-instance object)
        (print object)
        (print (get-thread-pool connection))))))
