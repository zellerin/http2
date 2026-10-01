(mgl-pax:define-package #:http2/scheduler
    (:use #:cl #:mgl-pax))

(in-package :http2/scheduler)

(defsection @scheduling (:title "Scheduled tasks in server")
  "We provide simple scheduling facility to delay running of tasks. Create an
instance of SCHEDULER class, add tasks to it with SCHEDULE-TASK and run tasks
that are due with RUN-MATURE-TASKS.

You may want to run the scheduler in a thread so that it is triggered while main
thread does something else (most likely wats for input). In this case, use
SCHEDULER-IN-THREAD class for the scheduler, start thread with
RUN-SCHEDULER-IN-THREAD and stop it with STOP-SCHEDULER-IN-THREAD. SCHEDULE-TASK
still works and RUN-MATURE-TASKS is run automatically and no longer needed. Of
course, proper discipline in using resources from two threads must be
maintained (locks, ...).

There is one scheduler (actually SCHEDULER-IN-THREAD) in variable *SCHEDULER*
predefined for general use."
  (scheduler class)
  (schedule-task generic-function)
  (run-mature-tasks function)
  (inactivity-time function)
  (*scheduler* variable)
  (scheduler-in-thread class)
  (run-scheduler-in-thread function)
  (stop-scheduler-in-thread function)
  (scheduler-empty-p function))

(deftype scheduled-action-type ()
  '(function () t))

(defclass scheduled-task ()
  ((internal-time-to-run :accessor get-internal-time-to-run :initarg :internal-time-to-run
                         :type fixnum)  ; actually non-negative fixnum
   (action-to-run        :accessor get-action-to-run        :initarg :action
                         :type scheduled-action-type)
   (action-name          :accessor get-action-name          :initarg :action-name
                         :type string))
  (:default-initargs :action-name "Unnamed")
  (:documentation "Task to be run. It has a time to run, action to run and name."))

(defmethod print-object ((task scheduled-task) stream)
  (if *print-escape*
      (print-unreadable-object (task stream)
        (if (eq task *dummy-last-task*)
            (format stream "dummy last task")
            (format stream "~a in ~as"
                    (or (get-action-name task) (get-action-to-run task))
                    (time-to-action task))))
      (princ (get-action-name task) stream)))

(defvar *dummy-last-task*
  (make-instance 'scheduled-task :internal-time-to-run most-positive-fixnum
                 :action-name "Dummy last tasks"))

(defun scheduler-empty-p (scheduler)
  (eql (car (get-scheduled-tasks scheduler)) *dummy-last-task*))

(defun time-to-action (task)
  (/ (- (get-internal-time-to-run task)
        (get-internal-real-time))
     1.0
     internal-time-units-per-second))

(defclass scheduler ()
  ((scheduled-tasks :accessor get-scheduled-tasks :initarg :scheduled-tasks)
   (name            :accessor get-name            :initarg :name))
  (:default-initargs
   :scheduled-tasks
   (list *dummy-last-task*)
   :name "A scheduler")
  (:documentation "Simple scheduler of delayed tasks. Holds a list of tasks to run."))

(defgeneric schedule-task (scheduler delay action name)
  (:method ((scheduler scheduler) delay action name)
    (with-slots (scheduled-tasks) scheduler
      (let* ((new-time-to-run (floor (+ (* internal-time-units-per-second delay)
                                        (get-internal-real-time))))
             (new-task (make-instance 'scheduled-task
                                      :internal-time-to-run new-time-to-run
                                      :action action
                                      :action-name name))
             (next-actions (member new-time-to-run scheduled-tasks
                                   :key #'get-internal-time-to-run
                                   :test #'<)))
        (setf (cdr next-actions) (cons (car next-actions) (cdr next-actions))
              (car next-actions) new-task)))
    scheduler)
  (:documentation
   "Make ACTION (a function without parameters) to be mature in the SCHEDULER after DELAY seconds.

Returns SCHEDULER.

NAME is used for printing and possibly in future for retrieval."))

(defun get-next-task (scheduler)
  (car (get-scheduled-tasks scheduler)))

(defun inactivity-time (scheduler)
  "How many seconds before next task in scheduler will mature?"
  (time-to-action (get-next-task scheduler)))

(defun run-mature-tasks (scheduler)
  "Run all mature tasks in the scheduler. Returns scheduler itself."
  (let* ((next-task (get-next-task scheduler)))
    (cond
      ((plusp (time-to-action next-task)) scheduler)
      (t
       (pop (get-scheduled-tasks scheduler))
       (funcall (get-action-to-run next-task))
       (run-mature-tasks scheduler)))))

(defmethod print-object ((scheduler scheduler) out)
  (print-unreadable-object (scheduler out :type t)
    (format out "~a task~:p, next ~a" (1- (length (get-scheduled-tasks scheduler)))
            (car (get-scheduled-tasks scheduler)))))

(defclass scheduler-in-thread (scheduler)
  ((thread          :accessor get-thread          :initarg :thread))
  (:default-initargs
   :thread nil)
  (:documentation
   "Simple scheduler of delayed tasks that runs in a thread."))

(defmethod schedule-task :after ((scheduler scheduler-in-thread) delay action name)
  "Add a new action to server with scheduler. If scheduler already has a thread,
wake it up by invoking CONTINUE restart."
  (with-slots (thread) scheduler
    (if thread
      (bt:interrupt-thread thread #'continue)
      (run-scheduler-in-thread scheduler))))

(defun run-scheduler-in-thread (scheduler)
  "Make a thread that runs tasks as they mature. CONTINUE restart can be used
during the sleep to re-asses next tasks."
  (setf (get-thread scheduler)
        (bt:make-thread (lambda ()
                          (unwind-protect
                               (loop
                                 (with-simple-restart (continue "Do next action.")
                                   (sleep (inactivity-time (run-mature-tasks scheduler)))))
                            (setf (get-thread scheduler) nil)))
                        :name (get-name scheduler))))

(defun stop-scheduler-in-thread (scheduler)
  (when (get-thread scheduler)
    (bt:destroy-thread (get-thread scheduler))))

(defvar *scheduler* (make-instance 'scheduler-in-thread))
