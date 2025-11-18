(defpackage #:hemis-v2.core.retry
  (:use #:cl)
  (:export
   #:with-retry
   #:with-exponential-backoff
   #:*default-max-retries*
   #:*default-initial-delay*
   #:*default-max-delay*
   #:*default-backoff-factor*
   #:retry-exhausted))

(in-package #:hemis-v2.core.retry)

;;; Configuration

(defparameter *default-max-retries* 3
  "Default maximum number of retry attempts")

(defparameter *default-initial-delay* 1.0
  "Default initial delay in seconds before first retry")

(defparameter *default-max-delay* 30.0
  "Default maximum delay in seconds between retries")

(defparameter *default-backoff-factor* 2.0
  "Default exponential backoff factor")

(defparameter *default-jitter* 0.1
  "Default jitter factor (0-1) to add randomness to delays")

;;; Conditions

(define-condition retry-exhausted (error)
  ((attempts :initarg :attempts :reader retry-attempts)
   (last-error :initarg :last-error :reader retry-last-error))
  (:report (lambda (condition stream)
             (format stream "Retry exhausted after ~A attempts. Last error: ~A"
                     (retry-attempts condition)
                     (retry-last-error condition))))
  (:documentation "Signaled when all retry attempts have been exhausted"))

;;; Retry Logic

(defun add-jitter (delay jitter-factor)
  "Add random jitter to delay to avoid thundering herd"
  (if (zerop jitter-factor)
      delay
      (let* ((jitter-amount (* delay jitter-factor))
             (jitter (- (random (* 2.0 jitter-amount)) jitter-amount)))
        (+ delay jitter))))

(defun calculate-delay (attempt initial-delay backoff-factor max-delay jitter)
  "Calculate delay for the given attempt number with exponential backoff"
  (let* ((base-delay (* initial-delay (expt backoff-factor (1- attempt))))
         (capped-delay (min base-delay max-delay))
         (jittered-delay (add-jitter capped-delay jitter)))
    (max 0.0 jittered-delay)))

(defun should-retry-p (condition retryable-conditions)
  "Check if the condition should trigger a retry"
  (if (null retryable-conditions)
      t  ; Retry all errors if no specific conditions specified
      (some (lambda (c) (typep condition c)) retryable-conditions)))

(defmacro with-retry ((&key (max-retries '*default-max-retries*)
                            (initial-delay '*default-initial-delay*)
                            (backoff-factor '*default-backoff-factor*)
                            (max-delay '*default-max-delay*)
                            (jitter '*default-jitter*)
                            (retryable-conditions nil)
                            (on-retry nil))
                      &body body)
  "Execute body with retry logic and exponential backoff.

Parameters:
  :max-retries - Maximum number of retry attempts (default: 3)
  :initial-delay - Initial delay in seconds before first retry (default: 1.0)
  :backoff-factor - Exponential backoff multiplier (default: 2.0)
  :max-delay - Maximum delay between retries (default: 30.0)
  :jitter - Jitter factor (0-1) for randomization (default: 0.1)
  :retryable-conditions - List of condition types that should trigger retry (default: all)
  :on-retry - Function called before each retry (receives attempt number and error)

Example:
  (with-retry (:max-retries 5
               :initial-delay 0.5
               :retryable-conditions '(database-error network-error)
               :on-retry (lambda (attempt error)
                          (format t \"Retry ~A after error: ~A~%\" attempt error)))
    (connect-to-database))"
  (let ((attempt-var (gensym "ATTEMPT"))
        (error-var (gensym "ERROR"))
        (max-retries-var (gensym "MAX-RETRIES"))
        (delay-var (gensym "DELAY")))
    `(let ((,max-retries-var ,max-retries)
           (,attempt-var 0))
       (block retry-block
         (tagbody
          retry-start
            (incf ,attempt-var)
            (handler-case
                (return-from retry-block (progn ,@body))
              (error (,error-var)
                (if (and (<= ,attempt-var ,max-retries-var)
                         (should-retry-p ,error-var ',retryable-conditions))
                    (progn
                      ;; Call on-retry hook if provided
                      ,(when on-retry
                         `(funcall ,on-retry ,attempt-var ,error-var))

                      ;; Calculate delay
                      (let ((,delay-var (calculate-delay ,attempt-var
                                                         ,initial-delay
                                                         ,backoff-factor
                                                         ,max-delay
                                                         ,jitter)))
                        ;; Log retry attempt
                        (format *error-output*
                                "~&[RETRY] Attempt ~A/~A failed: ~A. Retrying in ~,2Fs...~%"
                                ,attempt-var ,max-retries-var ,error-var ,delay-var)

                        ;; Sleep before retry
                        (sleep ,delay-var))

                      ;; Retry
                      (go retry-start))
                    ;; Max retries exhausted or non-retryable error
                    (progn
                      (format *error-output*
                              "~&[RETRY] Retry exhausted after ~A attempts~%"
                              ,attempt-var)
                      (error 'retry-exhausted
                             :attempts ,attempt-var
                             :last-error ,error-var))))))))))

(defmacro with-exponential-backoff ((&key (max-retries 3)
                                          (initial-delay 1.0)
                                          (retryable-conditions nil))
                                   &body body)
  "Convenience macro for retry with exponential backoff using default parameters"
  `(with-retry (:max-retries ,max-retries
                :initial-delay ,initial-delay
                :retryable-conditions ,retryable-conditions)
     ,@body))

;;; Circuit Breaker Pattern (for future implementation)

(defclass circuit-breaker ()
  ((name :initarg :name :reader circuit-name)
   (state :initform :closed :accessor circuit-state)
   (failure-count :initform 0 :accessor failure-count)
   (success-count :initform 0 :accessor success-count)
   (last-failure-time :initform nil :accessor last-failure-time)
   (failure-threshold :initarg :failure-threshold :reader failure-threshold :initform 5)
   (timeout :initarg :timeout :reader circuit-timeout :initform 60)
   (half-open-max-calls :initarg :half-open-max-calls :reader half-open-max-calls :initform 3))
  (:documentation "Circuit breaker for fault tolerance"))

(defmethod reset-circuit ((cb circuit-breaker))
  "Reset circuit breaker to closed state"
  (setf (circuit-state cb) :closed
        (failure-count cb) 0
        (success-count cb) 0
        (last-failure-time cb) nil))

(defmethod record-success ((cb circuit-breaker))
  "Record a successful operation"
  (incf (success-count cb))
  (when (eq (circuit-state cb) :half-open)
    (when (>= (success-count cb) (half-open-max-calls cb))
      (reset-circuit cb)
      (format t "~&[CIRCUIT-BREAKER] ~A: Closed (recovered)~%" (circuit-name cb)))))

(defmethod record-failure ((cb circuit-breaker))
  "Record a failed operation"
  (incf (failure-count cb))
  (setf (last-failure-time cb) (get-universal-time))

  (when (and (eq (circuit-state cb) :closed)
             (>= (failure-count cb) (failure-threshold cb)))
    (setf (circuit-state cb) :open)
    (format t "~&[CIRCUIT-BREAKER] ~A: Opened (too many failures)~%" (circuit-name cb)))

  (when (eq (circuit-state cb) :half-open)
    (setf (circuit-state cb) :open)
    (format t "~&[CIRCUIT-BREAKER] ~A: Opened (half-open test failed)~%" (circuit-name cb))))

(defmethod can-execute-p ((cb circuit-breaker))
  "Check if circuit breaker allows execution"
  (ecase (circuit-state cb)
    (:closed t)
    (:open
     ;; Check if timeout has elapsed to transition to half-open
     (when (and (last-failure-time cb)
                (>= (- (get-universal-time) (last-failure-time cb))
                    (circuit-timeout cb)))
       (setf (circuit-state cb) :half-open
             (success-count cb) 0)
       (format t "~&[CIRCUIT-BREAKER] ~A: Half-open (testing)~%" (circuit-name cb))
       t))
    (:half-open t)))

(defmacro with-circuit-breaker ((circuit-breaker) &body body)
  "Execute body with circuit breaker protection"
  (let ((cb-var (gensym "CB"))
        (result-var (gensym "RESULT")))
    `(let ((,cb-var ,circuit-breaker))
       (if (can-execute-p ,cb-var)
           (handler-case
               (let ((,result-var (progn ,@body)))
                 (record-success ,cb-var)
                 ,result-var)
             (error (e)
               (record-failure ,cb-var)
               (error e)))
           (error "Circuit breaker ~A is open" (circuit-name ,cb-var))))))

;;; Example usage:
;;;
;;; ;; Simple retry with defaults
;;; (with-retry ()
;;;   (connect-to-database))
;;;
;;; ;; Retry with custom parameters
;;; (with-retry (:max-retries 5
;;;              :initial-delay 0.5
;;;              :backoff-factor 2.0
;;;              :max-delay 30.0
;;;              :retryable-conditions '(database-error)
;;;              :on-retry (lambda (attempt error)
;;;                         (log-warning "Database connection failed, retrying..." attempt error)))
;;;   (execute-database-query))
;;;
;;; ;; Circuit breaker
;;; (defvar *db-circuit* (make-instance 'circuit-breaker :name "database"))
;;; (with-circuit-breaker (*db-circuit*)
;;;   (query-database))
