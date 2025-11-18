(defpackage #:hemis-v2.core.rate-limit
  (:use #:cl)
  (:import-from #:hemis-v2.core.errors
                #:api-error
                #:+api-rate-limit-exceeded+)
  (:export
   ;; Rate limiter class
   #:rate-limiter
   #:make-rate-limiter

   ;; Rate limiting operations
   #:check-rate-limit
   #:consume-token
   #:reset-rate-limit

   ;; Global rate limiters
   #:*global-rate-limiter*
   #:*api-rate-limiter*
   #:*search-rate-limiter*

   ;; Initialization
   #:initialize-rate-limiters
   #:shutdown-rate-limiters

   ;; Middleware
   #:with-rate-limit
   #:rate-limit-exceeded-p

   ;; Configuration
   #:configure-rate-limits))

(in-package #:hemis-v2.core.rate-limit)

;;; Token Bucket Rate Limiter
;;;
;;; Uses the token bucket algorithm:
;;; - Bucket holds tokens up to capacity
;;; - Tokens are added at a fixed rate
;;; - Each request consumes 1 token
;;; - If no tokens available, request is denied

(defclass rate-limiter ()
  ((capacity :initarg :capacity
             :accessor limiter-capacity
             :initform 100
             :documentation "Maximum number of tokens in the bucket")
   (refill-rate :initarg :refill-rate
                :accessor limiter-refill-rate
                :initform 10
                :documentation "Tokens added per second")
   (tokens :initarg :tokens
           :accessor limiter-tokens
           :documentation "Current number of tokens")
   (last-refill :initform (get-internal-real-time)
                :accessor limiter-last-refill
                :documentation "Timestamp of last token refill")
   (lock :initform (bt:make-lock "rate-limiter-lock")
         :accessor limiter-lock
         :documentation "Lock for thread-safe operations")
   (buckets :initform (make-hash-table :test 'equal)
            :accessor limiter-buckets
            :documentation "Per-client token buckets (key: client-id)"))
  (:documentation "Token bucket rate limiter with per-client tracking"))

(defmethod initialize-instance :after ((limiter rate-limiter) &key)
  (unless (slot-boundp limiter 'tokens)
    (setf (limiter-tokens limiter) (limiter-capacity limiter))))

(defun make-rate-limiter (&key (capacity 100) (refill-rate 10))
  "Create a new rate limiter

Parameters:
  capacity - Maximum number of tokens (burst size)
  refill-rate - Tokens added per second (sustained rate)

Example:
  ;; Allow 100 requests burst, 10 req/sec sustained
  (make-rate-limiter :capacity 100 :refill-rate 10)"
  (make-instance 'rate-limiter
                 :capacity capacity
                 :refill-rate refill-rate))

;;; Token Bucket Operations

(defun refill-tokens (limiter bucket-state)
  "Refill tokens based on elapsed time"
  (let* ((now (get-internal-real-time))
         (last-refill (getf bucket-state :last-refill))
         (current-tokens (getf bucket-state :tokens))
         (elapsed-seconds (/ (- now last-refill)
                            internal-time-units-per-second))
         (tokens-to-add (* elapsed-seconds (limiter-refill-rate limiter)))
         (new-tokens (min (limiter-capacity limiter)
                         (+ current-tokens tokens-to-add))))
    (list :tokens new-tokens
          :last-refill now)))

(defun get-bucket (limiter client-id)
  "Get or create bucket state for a client"
  (bt:with-lock-held ((limiter-lock limiter))
    (let ((buckets (limiter-buckets limiter)))
      (or (gethash client-id buckets)
          (setf (gethash client-id buckets)
                (list :tokens (limiter-capacity limiter)
                      :last-refill (get-internal-real-time)))))))

(defun check-rate-limit (limiter client-id)
  "Check if client has tokens available (doesn't consume)

Returns:
  (values allowed-p tokens-available tokens-capacity)"
  (bt:with-lock-held ((limiter-lock limiter))
    (let* ((bucket (get-bucket limiter client-id))
           (refilled (refill-tokens limiter bucket))
           (tokens (getf refilled :tokens)))
      ;; Update bucket state
      (setf (gethash client-id (limiter-buckets limiter)) refilled)
      (values (>= tokens 1.0)
              (floor tokens)
              (limiter-capacity limiter)))))

(defun consume-token (limiter client-id &optional (cost 1))
  "Attempt to consume a token for the client

Returns:
  (values success-p remaining-tokens retry-after-seconds)

Parameters:
  cost - Number of tokens to consume (default: 1)"
  (bt:with-lock-held ((limiter-lock limiter))
    (let* ((bucket (get-bucket limiter client-id))
           (refilled (refill-tokens limiter bucket))
           (tokens (getf refilled :tokens)))
      (if (>= tokens cost)
          ;; Success - consume token(s)
          (progn
            (setf (getf refilled :tokens) (- tokens cost))
            (setf (gethash client-id (limiter-buckets limiter)) refilled)
            (values t (floor (getf refilled :tokens)) 0))
          ;; Failure - calculate retry-after
          (let ((retry-after (ceiling (/ cost (limiter-refill-rate limiter)))))
            (values nil 0 retry-after))))))

(defun reset-rate-limit (limiter &optional client-id)
  "Reset rate limit for a client or all clients"
  (bt:with-lock-held ((limiter-lock limiter))
    (if client-id
        ;; Reset specific client
        (remhash client-id (limiter-buckets limiter))
        ;; Reset all clients
        (clrhash (limiter-buckets limiter)))))

(defun get-limiter-stats (limiter)
  "Get statistics about the rate limiter"
  (bt:with-lock-held ((limiter-lock limiter))
    (let ((buckets (limiter-buckets limiter))
          (total-clients 0)
          (total-tokens 0)
          (clients-limited 0))
      (maphash (lambda (client-id bucket)
                 (declare (ignore client-id))
                 (incf total-clients)
                 (let ((tokens (getf bucket :tokens)))
                   (incf total-tokens tokens)
                   (when (< tokens 1.0)
                     (incf clients-limited))))
               buckets)
      (list :capacity (limiter-capacity limiter)
            :refill-rate (limiter-refill-rate limiter)
            :total-clients total-clients
            :clients-limited clients-limited
            :avg-tokens (if (zerop total-clients) 0 (/ total-tokens total-clients))))))

;;; Global Rate Limiters

(defparameter *global-rate-limiter* nil
  "Global rate limiter for all API requests")

(defparameter *api-rate-limiter* nil
  "Rate limiter for API endpoints")

(defparameter *search-rate-limiter* nil
  "Rate limiter for search operations (more restrictive)")

(defun initialize-rate-limiters (&key (global-capacity 1000)
                                       (global-rate 100)
                                       (api-capacity 100)
                                       (api-rate 10)
                                       (search-capacity 50)
                                       (search-rate 5))
  "Initialize global rate limiters

Default limits:
  Global: 1000 burst, 100 req/sec
  API: 100 burst, 10 req/sec
  Search: 50 burst, 5 req/sec"
  (setf *global-rate-limiter*
        (make-rate-limiter :capacity global-capacity :refill-rate global-rate))
  (setf *api-rate-limiter*
        (make-rate-limiter :capacity api-capacity :refill-rate api-rate))
  (setf *search-rate-limiter*
        (make-rate-limiter :capacity search-capacity :refill-rate search-rate))
  (format t "Rate limiters initialized:~%")
  (format t "  Global: ~D burst, ~D req/sec~%" global-capacity global-rate)
  (format t "  API: ~D burst, ~D req/sec~%" api-capacity api-rate)
  (format t "  Search: ~D burst, ~D req/sec~%" search-capacity search-rate))

(defun configure-rate-limits (&key global-capacity global-rate
                                   api-capacity api-rate
                                   search-capacity search-rate)
  "Configure rate limiter settings"
  (initialize-rate-limiters
   :global-capacity (or global-capacity 1000)
   :global-rate (or global-rate 100)
   :api-capacity (or api-capacity 100)
   :api-rate (or api-rate 10)
   :search-capacity (or search-capacity 50)
   :search-rate (or search-rate 5)))

(defun shutdown-rate-limiters ()
  "Shutdown and clear all rate limiters"
  (when *global-rate-limiter*
    (reset-rate-limit *global-rate-limiter*))
  (when *api-rate-limiter*
    (reset-rate-limit *api-rate-limiter*))
  (when *search-rate-limiter*
    (reset-rate-limit *search-rate-limiter*))
  (setf *global-rate-limiter* nil
        *api-rate-limiter* nil
        *search-rate-limiter* nil))

;;; Middleware and Helpers

(define-condition rate-limit-exceeded (error)
  ((retry-after :initarg :retry-after :reader retry-after)
   (client-id :initarg :client-id :reader client-id))
  (:report (lambda (condition stream)
             (format stream "Rate limit exceeded for client ~A. Retry after ~D seconds."
                     (client-id condition)
                     (retry-after condition))))
  (:documentation "Signaled when rate limit is exceeded"))

(defun rate-limit-exceeded-p (condition)
  "Check if condition is a rate limit error"
  (typep condition 'rate-limit-exceeded))

(defmacro with-rate-limit ((limiter client-id &key (cost 1) (on-exceeded nil)) &body body)
  "Execute body with rate limiting

If rate limit is exceeded, either:
- Signal rate-limit-exceeded condition (default)
- Execute on-exceeded form if provided

Example:
  (with-rate-limit (*api-rate-limiter* \"client-123\")
    (process-api-request))"
  (let ((success-var (gensym "SUCCESS"))
        (remaining-var (gensym "REMAINING"))
        (retry-var (gensym "RETRY")))
    `(multiple-value-bind (,success-var ,remaining-var ,retry-var)
         (consume-token ,limiter ,client-id ,cost)
       (if ,success-var
           (progn ,@body)
           ,(if on-exceeded
                on-exceeded
                `(error 'rate-limit-exceeded
                       :retry-after ,retry-var
                       :client-id ,client-id))))))

(defun get-client-id (request)
  "Extract client identifier from HTTP request

Uses (in order of preference):
1. X-Client-ID header
2. IP address
3. Session ID

For now, returns a placeholder. Should be implemented based on
actual request structure."
  (declare (ignore request))
  ;; TODO: Extract from actual request
  ;; For now, use IP address or default
  "default-client")

(defun format-rate-limit-headers (limiter client-id)
  "Format HTTP headers for rate limit information

Returns:
  (X-RateLimit-Limit . capacity)
  (X-RateLimit-Remaining . remaining)
  (X-RateLimit-Reset . reset-time)"
  (multiple-value-bind (allowed-p remaining capacity)
      (check-rate-limit limiter client-id)
    (declare (ignore allowed-p))
    (list (cons "X-RateLimit-Limit" (format nil "~D" capacity))
          (cons "X-RateLimit-Remaining" (format nil "~D" remaining))
          (cons "X-RateLimit-Reset" (format nil "~D" (+ (get-universal-time) 1))))))

;;; Example usage:
;;;
;;; ;; Initialize on startup
;;; (initialize-rate-limiters)
;;;
;;; ;; Use in API handler
;;; (defun handle-api-request (request)
;;;   (let ((client-id (get-client-ip request)))
;;;     (with-rate-limit (*api-rate-limiter* client-id)
;;;       (process-request request))))
;;;
;;; ;; Check without consuming
;;; (multiple-value-bind (allowed tokens capacity)
;;;     (check-rate-limit *api-rate-limiter* "client-123")
;;;   (format t "Allowed: ~A, Tokens: ~D/~D~%" allowed tokens capacity))
;;;
;;; ;; Get statistics
;;; (get-limiter-stats *api-rate-limiter*)
;;; ; => (:CAPACITY 100 :REFILL-RATE 10 :TOTAL-CLIENTS 5 :CLIENTS-LIMITED 1)
;;;
;;; ;; Reset specific client
;;; (reset-rate-limit *api-rate-limiter* "abusive-client")
