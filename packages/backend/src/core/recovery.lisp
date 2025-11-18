;;;; recovery.lisp
;;;; Error handling and recovery strategies for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Error Classification
;;; ----------------------------------------------------------------------------

(defun transient-error-p (error)
  "Check if an error is transient (can be retried)."
  (and (typep error 'simple-error)
       (let ((error-str (princ-to-string error)))
         (or (search "timeout" error-str :test #'char-equal)
             (search "connection" error-str :test #'char-equal)
             (search "temporary" error-str :test #'char-equal)
             (search "unavailable" error-str :test #'char-equal)))))

(defun permanent-error-p (error)
  "Check if an error is permanent (should not be retried)."
  (or (typep error 'hemis-config-error)
      (and (typep error 'hemis-file-error)
           (search "not found" (princ-to-string error) :test #'char-equal))
      (and (typep error 'simple-error)
           (or (search "invalid" (princ-to-string error) :test #'char-equal)
               (search "forbidden" (princ-to-string error) :test #'char-equal)))))

;;; ----------------------------------------------------------------------------
;;; Retry Logic with Exponential Backoff
;;; ----------------------------------------------------------------------------

(defstruct retry-config
  "Configuration for retry logic"
  (max-attempts 3 :type integer)
  (initial-backoff-ms 100 :type number)
  (max-backoff-ms 10000 :type number)
  (backoff-multiplier 2.0 :type number)
  (jitter-p t :type boolean))

(defparameter *default-retry-config* (make-retry-config)
  "Default retry configuration")

(defun calculate-backoff (attempt config)
  "Calculate backoff time for ATTEMPT using exponential backoff."
  (let* ((base-backoff (* (retry-config-initial-backoff-ms config)
                          (expt (retry-config-backoff-multiplier config)
                               (1- attempt))))
         (capped-backoff (min base-backoff (retry-config-max-backoff-ms config)))
         (jitter (if (retry-config-jitter-p config)
                    (* capped-backoff (random 0.2))  ; +/- 20% jitter
                    0)))
    (+ capped-backoff jitter)))

(defmacro with-retry ((&key (max-attempts 3)
                            (initial-backoff-ms 100)
                            (max-backoff-ms 10000)
                            (backoff-multiplier 2.0)
                            (on-retry nil))
                      &body body)
  "Execute BODY with retry logic and exponential backoff.

   Example:
   (with-retry (:max-attempts 5 :initial-backoff-ms 200)
     (fetch-remote-data url))"
  (let ((attempt-var (gensym "ATTEMPT"))
        (config-var (gensym "CONFIG"))
        (error-var (gensym "ERROR"))
        (backoff-var (gensym "BACKOFF")))
    `(let ((,config-var (make-retry-config
                         :max-attempts ,max-attempts
                         :initial-backoff-ms ,initial-backoff-ms
                         :max-backoff-ms ,max-backoff-ms
                         :backoff-multiplier ,backoff-multiplier)))
       (loop for ,attempt-var from 1 to (retry-config-max-attempts ,config-var)
             do (handler-case
                    (return (progn ,@body))
                  (error (,error-var)
                    (if (or (permanent-error-p ,error-var)
                            (= ,attempt-var (retry-config-max-attempts ,config-var)))
                        ;; Permanent error or last attempt - give up
                        (progn
                          (log-error "Operation failed after ~D attempts: ~A"
                                    ,attempt-var ,error-var)
                          (error ,error-var))
                        ;; Transient error - retry with backoff
                        (let ((,backoff-var (calculate-backoff ,attempt-var ,config-var)))
                          (log-warn "Attempt ~D/~D failed: ~A. Retrying in ~Dms..."
                                   ,attempt-var
                                   (retry-config-max-attempts ,config-var)
                                   ,error-var
                                   ,backoff-var)
                          ,@(when on-retry `((funcall ,on-retry ,attempt-var ,error-var)))
                          (sleep (/ ,backoff-var 1000.0))))))))))

;;; ----------------------------------------------------------------------------
;;; Circuit Breaker Pattern
;;; ----------------------------------------------------------------------------

(defstruct circuit-breaker
  "Circuit breaker state"
  (name nil :type (or null string))
  (state :closed :type keyword)  ; :closed, :open, :half-open
  (failure-count 0 :type integer)
  (success-count 0 :type integer)
  (last-failure-time 0 :type number)
  (failure-threshold 5 :type integer)
  (timeout-ms 60000 :type number)  ; Time before transitioning from open to half-open
  (success-threshold 2 :type integer))  ; Successes needed in half-open before closing

(defparameter *circuit-breakers* (make-hash-table :test 'equal)
  "Hash table of circuit breakers by name")

(defun get-circuit-breaker (name &key (failure-threshold 5) (timeout-ms 60000))
  "Get or create a circuit breaker by name."
  (or (gethash name *circuit-breakers*)
      (setf (gethash name *circuit-breakers*)
            (make-circuit-breaker :name name
                                 :failure-threshold failure-threshold
                                 :timeout-ms timeout-ms))))

(defun circuit-breaker-should-allow-p (breaker)
  "Check if circuit breaker should allow a request."
  (ecase (circuit-breaker-state breaker)
    (:closed t)
    (:half-open t)
    (:open
     ;; Check if timeout has elapsed
     (let ((elapsed (- (timestamp) (circuit-breaker-last-failure-time breaker))))
       (when (> elapsed (/ (circuit-breaker-timeout-ms breaker) 1000.0))
         ;; Transition to half-open
         (setf (circuit-breaker-state breaker) :half-open)
         (setf (circuit-breaker-success-count breaker) 0)
         (log-info "Circuit breaker ~A transitioning to half-open"
                  (circuit-breaker-name breaker))
         t)))))

(defun circuit-breaker-record-success (breaker)
  "Record a successful request."
  (ecase (circuit-breaker-state breaker)
    (:closed
     (setf (circuit-breaker-failure-count breaker) 0))
    (:half-open
     (incf (circuit-breaker-success-count breaker))
     (when (>= (circuit-breaker-success-count breaker)
              (circuit-breaker-success-threshold breaker))
       ;; Transition back to closed
       (setf (circuit-breaker-state breaker) :closed)
       (setf (circuit-breaker-failure-count breaker) 0)
       (setf (circuit-breaker-success-count breaker) 0)
       (log-info "Circuit breaker ~A closed after recovery"
                (circuit-breaker-name breaker))))
    (:open
     ;; Should not happen, but reset if it does
     (setf (circuit-breaker-state breaker) :closed)
     (setf (circuit-breaker-failure-count breaker) 0))))

(defun circuit-breaker-record-failure (breaker)
  "Record a failed request."
  (ecase (circuit-breaker-state breaker)
    ((:closed :half-open)
     (incf (circuit-breaker-failure-count breaker))
     (when (>= (circuit-breaker-failure-count breaker)
              (circuit-breaker-failure-threshold breaker))
       ;; Open the circuit
       (setf (circuit-breaker-state breaker) :open)
       (setf (circuit-breaker-last-failure-time breaker) (timestamp))
       (log-error "Circuit breaker ~A opened after ~D failures"
                 (circuit-breaker-name breaker)
                 (circuit-breaker-failure-count breaker))))
    (:open
     ;; Already open, update timestamp
     (setf (circuit-breaker-last-failure-time breaker) (timestamp)))))

(defmacro with-circuit-breaker (name &body body)
  "Execute BODY with circuit breaker protection.

   Example:
   (with-circuit-breaker \"external-api\"
     (call-external-api))"
  (let ((breaker-var (gensym "BREAKER"))
        (error-var (gensym "ERROR")))
    `(let ((,breaker-var (get-circuit-breaker ,name)))
       (unless (circuit-breaker-should-allow-p ,breaker-var)
         (error "Circuit breaker ~A is open" ,name))
       (handler-case
           (prog1 (progn ,@body)
             (circuit-breaker-record-success ,breaker-var))
         (error (,error-var)
           (circuit-breaker-record-failure ,breaker-var)
           (error ,error-var))))))

;;; ----------------------------------------------------------------------------
;;; Timeout Handling
;;; ----------------------------------------------------------------------------

#+sbcl
(defmacro with-timeout (timeout-seconds &body body)
  "Execute BODY with a timeout.

   Example:
   (with-timeout 5
     (long-running-operation))"
  (let ((result-var (gensym "RESULT"))
        (timeout-var (gensym "TIMEOUT")))
    `(let ((,timeout-var ,timeout-seconds))
       (handler-case
           (sb-ext:with-timeout ,timeout-var
             (let ((,result-var (progn ,@body)))
               ,result-var))
         (sb-ext:timeout ()
           (error "Operation timed out after ~A seconds" ,timeout-var))))))

#-sbcl
(defmacro with-timeout (timeout-seconds &body body)
  "Execute BODY (timeout not implemented for this Lisp)."
  (declare (ignore timeout-seconds))
  `(progn ,@body))

;;; ----------------------------------------------------------------------------
;;; Graceful Degradation
;;; ----------------------------------------------------------------------------

(defmacro with-fallback (fallback-value &body body)
  "Execute BODY, returning FALLBACK-VALUE on error.

   Example:
   (with-fallback nil
     (fetch-optional-data))"
  (let ((error-var (gensym "ERROR")))
    `(handler-case
         (progn ,@body)
       (error (,error-var)
         (log-warn "Operation failed, using fallback: ~A" ,error-var)
         ,fallback-value))))

(defmacro try-all (&rest forms)
  "Try each form in sequence, returning the first successful result.

   Example:
   (try-all
     (fetch-from-primary-source)
     (fetch-from-secondary-source)
     (fetch-from-cache)
     (default-value))"
  (if (null forms)
      nil
      (let ((error-var (gensym "ERROR")))
        `(handler-case
             ,(first forms)
           (error (,error-var)
             (log-debug "Try failed: ~A, trying next option" ,error-var)
             (try-all ,@(rest forms)))))))

;;; ----------------------------------------------------------------------------
;;; Error Aggregation
;;; ----------------------------------------------------------------------------

(defstruct error-stats
  "Statistics for a specific error type"
  (error-type nil :type (or null symbol))
  (count 0 :type integer)
  (first-seen 0 :type number)
  (last-seen 0 :type number)
  (samples nil :type list))  ; Last N error messages

(defparameter *error-stats* (make-hash-table :test 'eq)
  "Hash table of error statistics by type")

(defparameter *max-error-samples* 10
  "Maximum number of error samples to keep")

(defun record-error-stats (error)
  "Record statistics for an error."
  (let* ((error-type (type-of error))
         (stats (gethash error-type *error-stats*)))
    (if stats
        (progn
          (incf (error-stats-count stats))
          (setf (error-stats-last-seen stats) (timestamp))
          ;; Add to samples
          (push (princ-to-string error) (error-stats-samples stats))
          (when (> (length (error-stats-samples stats)) *max-error-samples*)
            (setf (error-stats-samples stats)
                  (subseq (error-stats-samples stats) 0 *max-error-samples*))))
        (setf (gethash error-type *error-stats*)
              (make-error-stats :error-type error-type
                               :count 1
                               :first-seen (timestamp)
                               :last-seen (timestamp)
                               :samples (list (princ-to-string error)))))))

(defun get-error-stats ()
  "Get error statistics report."
  (let ((stats-list nil))
    (maphash (lambda (type stats)
               (declare (ignore type))
               (push (list :error-type (error-stats-error-type stats)
                          :count (error-stats-count stats)
                          :first-seen (error-stats-first-seen stats)
                          :last-seen (error-stats-last-seen stats)
                          :recent-samples (subseq (error-stats-samples stats)
                                                 0 (min 3 (length (error-stats-samples stats)))))
                     stats-list))
             *error-stats*)
    (sort stats-list #'> :key (lambda (s) (getf s :count)))))

(defun clear-error-stats ()
  "Clear all error statistics."
  (clrhash *error-stats*)
  (log-info "Error statistics cleared"))

;;; ----------------------------------------------------------------------------
;;; Comprehensive Error Handling
;;; ----------------------------------------------------------------------------

(defmacro with-error-handling ((&key (retry nil)
                                     (circuit-breaker nil)
                                     (timeout nil)
                                     (fallback nil)
                                     (log-errors t))
                               &body body)
  "Comprehensive error handling combining multiple strategies.

   Example:
   (with-error-handling (:retry t :circuit-breaker \"db\" :timeout 5 :fallback nil)
     (query-database))"
  (let ((forms body))
    ;; Wrap in timeout if specified (innermost)
    (when timeout
      (setf forms `((with-timeout ,timeout ,@forms))))
    ;; Wrap in circuit breaker if specified
    (when circuit-breaker
      (setf forms `((with-circuit-breaker ,circuit-breaker ,@forms))))
    ;; Wrap in retry if specified
    (when retry
      (let ((retry-opts (if (listp retry) retry '())))
        (setf forms `((with-retry ,retry-opts ,@forms)))))
    ;; Wrap in fallback if specified (outermost, catches retry failures)
    (when fallback
      (setf forms `((with-fallback ,fallback ,@forms))))
    ;; Wrap in error logging if enabled
    (if log-errors
        (let ((error-var (gensym "ERROR")))
          `(handler-case
               (progn ,@forms)
             (error (,error-var)
               (record-error-stats ,error-var)
               (record-error)
               (log-error "Error in protected section: ~A" ,error-var)
               (error ,error-var))))
        `(progn ,@forms))))

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun initialize-error-handling ()
  "Initialize error handling system."
  (clear-error-stats)
  (clrhash *circuit-breakers*)
  (log-info "Error handling system initialized"))
