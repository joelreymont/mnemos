;;;; security.lisp
;;;; Security utilities for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Input Validation
;;; ----------------------------------------------------------------------------

(defun valid-string-p (value &key (min-length 0) (max-length nil) (pattern nil))
  "Validate a string value against constraints.

   Options:
   - min-length: Minimum string length (default 0)
   - max-length: Maximum string length (default nil = no limit)
   - pattern: Regular expression pattern (default nil = no pattern check, requires cl-ppcre)"
  (declare (ignore pattern))  ; Pattern matching requires cl-ppcre, not yet available
  (and (stringp value)
       (>= (length value) min-length)
       (or (null max-length) (<= (length value) max-length))))

(defun valid-integer-p (value &key (min nil) (max nil))
  "Validate an integer value against constraints.

   Options:
   - min: Minimum value (default nil = no minimum)
   - max: Maximum value (default nil = no maximum)"
  (and (integerp value)
       (or (null min) (>= value min))
       (or (null max) (<= value max))))

(defun valid-keyword-p (value &key (allowed nil))
  "Validate a keyword value.

   Options:
   - allowed: List of allowed keywords (default nil = any keyword allowed)"
  (and (keywordp value)
       (or (null allowed) (member value allowed :test #'eq))))

(defun valid-list-p (value &key (min-length 0) (max-length nil) (element-validator nil))
  "Validate a list value against constraints.

   Options:
   - min-length: Minimum list length (default 0)
   - max-length: Maximum list length (default nil = no limit)
   - element-validator: Function to validate each element (default nil = no validation)"
  (and (listp value)
       (>= (length value) min-length)
       (or (null max-length) (<= (length value) max-length))
       (or (null element-validator)
           (every element-validator value))))

(defun validate-input (spec value)
  "Validate VALUE against SPEC.

   SPEC format:
   - (:string &key min-length max-length pattern)
   - (:integer &key min max)
   - (:keyword &key allowed)
   - (:list &key min-length max-length element-validator)
   - (:optional SPEC) - Value can be nil or match SPEC
   - (:one-of SPEC1 SPEC2 ...) - Value matches one of the specs

   Returns: (values valid-p error-message)

   Example:
   (validate-input '(:string :min-length 1 :max-length 100) \"hello\")"
  (cond
    ;; Handle nil
    ((null spec)
     (values (null value) "Value must be nil"))

    ;; Handle optional
    ((and (listp spec) (eq (first spec) :optional))
     (if (null value)
         (values t nil)
         (validate-input (second spec) value)))

    ;; Handle one-of
    ((and (listp spec) (eq (first spec) :one-of))
     (loop for sub-spec in (rest spec)
           do (multiple-value-bind (valid-p error-msg) (validate-input sub-spec value)
                (when valid-p
                  (return-from validate-input (values t nil))))
           finally (return (values nil (format nil "Value ~S does not match any of the allowed specs" value)))))

    ;; Handle string
    ((and (listp spec) (eq (first spec) :string))
     (let ((opts (rest spec)))
       (if (apply #'valid-string-p value opts)
           (values t nil)
           (values nil (format nil "Invalid string: ~S (constraints: ~S)" value opts)))))

    ;; Handle integer
    ((and (listp spec) (eq (first spec) :integer))
     (let ((opts (rest spec)))
       (if (apply #'valid-integer-p value opts)
           (values t nil)
           (values nil (format nil "Invalid integer: ~S (constraints: ~S)" value opts)))))

    ;; Handle keyword
    ((and (listp spec) (eq (first spec) :keyword))
     (let ((opts (rest spec)))
       (if (apply #'valid-keyword-p value opts)
           (values t nil)
           (values nil (format nil "Invalid keyword: ~S (constraints: ~S)" value opts)))))

    ;; Handle list
    ((and (listp spec) (eq (first spec) :list))
     (let ((opts (rest spec)))
       (if (apply #'valid-list-p value opts)
           (values t nil)
           (values nil (format nil "Invalid list: ~S (constraints: ~S)" value opts)))))

    ;; Unknown spec
    (t
     (values nil (format nil "Unknown validation spec: ~S" spec)))))

(defmacro with-validated-input ((var spec value) &body body)
  "Validate VALUE against SPEC, bind to VAR, and execute BODY.
   Signals error if validation fails.

   Example:
   (with-validated-input (name '(:string :min-length 1) user-input)
     (process-name name))"
  (let ((valid-p-var (gensym "VALID-P"))
        (error-msg-var (gensym "ERROR-MSG")))
    `(multiple-value-bind (,valid-p-var ,error-msg-var)
         (validate-input ,spec ,value)
       (unless ,valid-p-var
         (error "Validation failed: ~A" ,error-msg-var))
       (let ((,var ,value))
         ,@body))))

;;; ----------------------------------------------------------------------------
;;; Path Traversal Protection
;;; ----------------------------------------------------------------------------

(defun normalize-path (path)
  "Normalize a path by resolving . and .. components.
   Returns the normalized path or nil if invalid."
  (when (and path (stringp path))
    (let ((components (split-string path "/")))
      ;; Remove empty and "." components, handle ".."
      (let ((stack nil))
        (dolist (component components)
          (cond
            ((or (string= component "") (string= component "."))
             ;; Skip empty and current directory
             nil)
            ((string= component "..")
             ;; Go up one level (if possible)
             (pop stack))
            (t
             ;; Add component to stack
             (push component stack))))
        ;; Reconstruct path
        (if stack
            (format nil "~{~A~^/~}" (reverse stack))
            "")))))

(defun safe-path-p (path &key (base-dir nil) (allowed-extensions nil))
  "Check if PATH is safe (no path traversal, within base-dir).

   Options:
   - base-dir: Base directory that path must be within (default nil = no check)
   - allowed-extensions: List of allowed file extensions (default nil = any)

   Returns: (values safe-p reason)"
  (unless (stringp path)
    (return-from safe-path-p (values nil "Path must be a string")))

  ;; Check for suspicious patterns
  (when (or (search ".." path)
            (search "~" path)
            (and (> (length path) 0) (char= (char path 0) #\/)))
    (return-from safe-path-p (values nil "Path contains suspicious patterns")))

  ;; Normalize path
  (let ((normalized (normalize-path path)))
    (unless normalized
      (return-from safe-path-p (values nil "Path normalization failed")))

    ;; Check base directory
    (when base-dir
      (let ((full-path (format nil "~A/~A" base-dir normalized)))
        (unless (and (>= (length full-path) (length base-dir))
                    (string= base-dir full-path :end2 (length base-dir)))
          (return-from safe-path-p (values nil "Path escapes base directory")))))

    ;; Check extension
    (when allowed-extensions
      (let ((ext-pos (position #\. normalized :from-end t)))
        (if ext-pos
            (let ((ext (subseq normalized (1+ ext-pos))))
              (unless (member ext allowed-extensions :test #'string=)
                (return-from safe-path-p (values nil "File extension not allowed"))))
            (return-from safe-path-p (values nil "File has no extension")))))

    (values t normalized)))

(defmacro with-safe-path ((var path &key base-dir allowed-extensions) &body body)
  "Validate PATH is safe, normalize it, bind to VAR, and execute BODY.
   Signals error if path is unsafe.

   Example:
   (with-safe-path (safe-path user-path :base-dir \"/home/user/data\")
     (read-file safe-path))"
  (let ((safe-p-var (gensym "SAFE-P"))
        (reason-var (gensym "REASON"))
        (normalized-var (gensym "NORMALIZED")))
    `(multiple-value-bind (,safe-p-var ,normalized-var)
         (safe-path-p ,path :base-dir ,base-dir :allowed-extensions ,allowed-extensions)
       (unless ,safe-p-var
         (error "Unsafe path: ~A (reason: ~A)" ,path ,normalized-var))
       (let ((,var (if (and ,base-dir ,normalized-var)
                      (format nil "~A/~A" ,base-dir ,normalized-var)
                      ,normalized-var)))
         ,@body))))

;;; ----------------------------------------------------------------------------
;;; Rate Limiting
;;; ----------------------------------------------------------------------------

(defstruct rate-limiter
  "Rate limiter state"
  (name nil :type (or null string))
  (max-requests 100 :type integer)           ; Max requests per window
  (window-seconds 60 :type integer)          ; Time window in seconds
  (requests (make-hash-table :test 'equal) :type hash-table))  ; client-id -> request-times

(defun cleanup-rate-limiter (limiter)
  "Remove expired request records from rate limiter."
  (let ((now (timestamp))
        (window (rate-limiter-window-seconds limiter))
        (requests (rate-limiter-requests limiter)))
    (maphash (lambda (client-id times)
               (let ((recent (remove-if (lambda (time)
                                         (> (- now time) window))
                                       times)))
                 (if recent
                     (setf (gethash client-id requests) recent)
                     (remhash client-id requests))))
             requests)))

(defun check-rate-limit (limiter client-id)
  "Check if CLIENT-ID is within rate limit.
   Returns: (values allowed-p requests-remaining reset-time)"
  (cleanup-rate-limiter limiter)

  (let* ((now (timestamp))
         (window (rate-limiter-window-seconds limiter))
         (max-requests (rate-limiter-max-requests limiter))
         (requests (rate-limiter-requests limiter))
         (times (gethash client-id requests)))

    ;; Count recent requests
    (let ((recent-count (length times)))
      (if (>= recent-count max-requests)
          ;; Rate limited
          (let* ((oldest-time (car (last times)))
                 (reset-time (+ oldest-time window)))
            (values nil 0 reset-time))
          ;; Allowed
          (values t (- max-requests recent-count) (+ now window))))))

(defun record-request (limiter client-id)
  "Record a request from CLIENT-ID."
  (let ((now (timestamp))
        (requests (rate-limiter-requests limiter)))
    (push now (gethash client-id requests nil))))

(defmacro with-rate-limit ((limiter client-id &key (on-limit-exceeded nil)) &body body)
  "Execute BODY if CLIENT-ID is within rate limit, otherwise signal error or execute ON-LIMIT-EXCEEDED.

   Example:
   (with-rate-limit (*api-rate-limiter* client-ip)
     (handle-api-request))"
  (let ((allowed-var (gensym "ALLOWED"))
        (remaining-var (gensym "REMAINING"))
        (reset-var (gensym "RESET")))
    `(multiple-value-bind (,allowed-var ,remaining-var ,reset-var)
         (check-rate-limit ,limiter ,client-id)
       (if ,allowed-var
           (progn
             (record-request ,limiter ,client-id)
             ,@body)
           ,(if on-limit-exceeded
                on-limit-exceeded
                `(error "Rate limit exceeded for ~A. Reset at ~A" ,client-id ,reset-var))))))

;;; ----------------------------------------------------------------------------
;;; Global Rate Limiters
;;; ----------------------------------------------------------------------------

(defparameter *api-rate-limiter* (make-rate-limiter :name "api" :max-requests 100 :window-seconds 60)
  "Rate limiter for API requests (100 requests per minute)")

(defparameter *search-rate-limiter* (make-rate-limiter :name "search" :max-requests 20 :window-seconds 60)
  "Rate limiter for search requests (20 requests per minute)")

(defparameter *index-rate-limiter* (make-rate-limiter :name "index" :max-requests 10 :window-seconds 60)
  "Rate limiter for indexing requests (10 requests per minute)")

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun initialize-security ()
  "Initialize security subsystem."
  ;; Clear rate limiters
  (cleanup-rate-limiter *api-rate-limiter*)
  (cleanup-rate-limiter *search-rate-limiter*)
  (cleanup-rate-limiter *index-rate-limiter*)
  (log-info "Security subsystem initialized"))
