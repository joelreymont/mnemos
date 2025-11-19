;;;; Performance Profiling for Hemis v2
;;;;
;;;; SBCL profiler integration and flame graph generation

(defpackage #:hemis-v2/profiling
  (:use #:cl)
  (:export #:start-profiling
           #:stop-profiling
           #:profile-function
           #:generate-flame-graph
           #:with-profiling))

(in-package #:hemis-v2/profiling)

;;; Profiling state

(defvar *profiling-active* nil
  "Is profiling currently active")

(defvar *profile-results* nil
  "Last profiling results")

;;; Profiling control

(defun start-profiling (&key (mode :cpu) (sample-interval 0.01))
  "Start statistical profiling"
  (when *profiling-active*
    (warn "Profiling already active")
    (return-from start-profiling nil))

  (setf *profiling-active* t)

  #+sbcl
  (progn
    (require :sb-sprof)
    (funcall (find-symbol "START-PROFILING" :sb-sprof)
             :mode mode
             :sample-interval sample-interval))

  (format t "~&Profiling started (mode: ~A)~%" mode)
  t)

(defun stop-profiling ()
  "Stop profiling and return results"
  (unless *profiling-active*
    (warn "Profiling not active")
    (return-from stop-profiling nil))

  #+sbcl
  (progn
    (funcall (find-symbol "STOP-PROFILING" :sb-sprof))
    (setf *profile-results*
          (with-output-to-string (stream)
            (funcall (find-symbol "REPORT" :sb-sprof) :stream stream))))

  (setf *profiling-active* nil)
  (format t "~&Profiling stopped~%")
  *profile-results*)

(defmacro with-profiling ((&key (mode :cpu) (sample-interval 0.01)) &body body)
  "Execute body with profiling enabled"
  `(progn
     (start-profiling :mode ,mode :sample-interval ,sample-interval)
     (unwind-protect
         (progn ,@body)
       (stop-profiling))))

(defmacro profile-function (function-name &rest args)
  "Profile a single function call"
  `(with-profiling ()
     (,function-name ,@args)))

;;; Flame graph generation

(defun generate-flame-graph (&optional (output-file "profiling/flamegraph.svg"))
  "Generate flame graph from profiling data"
  (unless *profile-results*
    (error "No profiling data available. Run profiling first."))

  (ensure-directories-exist (directory-namestring output-file))

  #+sbcl
  (progn
    (require :sb-sprof)
    (with-open-file (out output-file
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create)
      (funcall (find-symbol "REPORT" :sb-sprof)
               :type :graph
               :stream out)))

  (format t "~&Flame graph generated: ~A~%" output-file)
  output-file)

;;; Memory profiling

(defun memory-profile ()
  "Show current memory statistics"
  #+sbcl
  (list :bytes-consed (sb-ext:get-bytes-consed)
        :dynamic-usage (sb-kernel:dynamic-usage)
        :static-usage (sb-kernel:static-space-usage)
        :control-stack-usage (sb-kernel::control-stack-usage)
        :binding-stack-usage (sb-kernel::binding-stack-usage))
  #-sbcl
  (warn "Memory profiling not available on this implementation"))

;;; Allocation profiling

(defmacro with-allocation-profiling (&body body)
  "Profile memory allocations in body"
  (let ((start (gensym "START"))
        (end (gensym "END")))
    `(let ((,start #+sbcl (sb-ext:get-bytes-consed)
                   #-sbcl 0))
       (prog1
           (progn ,@body)
         (let ((,end #+sbcl (sb-ext:get-bytes-consed)
                     #-sbcl 0))
           (format t "~&Allocated: ~:D bytes (~:D MB)~%"
                   (- ,end ,start)
                   (floor (- ,end ,start) (* 1024 1024))))))))
