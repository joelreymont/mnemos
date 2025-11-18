(defpackage #:hemis-v2.core.errors
  (:use #:cl)
  (:export
   ;; Error conditions
   #:hemis-error
   #:database-error
   #:api-error
   #:ast-error
   #:file-error
   #:validation-error

   ;; Error code constants
   #:+db-init-error+
   #:+db-connection-error+
   #:+db-query-error+
   #:+api-invalid-request+
   #:+api-invalid-params+
   #:+api-method-not-found+
   #:+ast-parse-error+
   #:+file-not-found+
   #:+validation-failed+

   ;; Error handling functions
   #:make-error-response
   #:format-error
   #:error-code
   #:error-message
   #:error-details))

(in-package #:hemis-v2.core.errors)

;;; Error Code Constants

;; Database errors (1000-1999)
(defconstant +db-init-error+ 1000 "Database initialization failed")
(defconstant +db-connection-error+ 1001 "Database connection failed")
(defconstant +db-query-error+ 1002 "Database query failed")
(defconstant +db-transaction-error+ 1003 "Database transaction failed")
(defconstant +db-integrity-error+ 1004 "Database integrity constraint violated")

;; API errors (2000-2999)
(defconstant +api-invalid-request+ 2000 "Invalid JSON-RPC request")
(defconstant +api-invalid-params+ 2001 "Invalid parameters")
(defconstant +api-method-not-found+ 2002 "Method not found")
(defconstant +api-internal-error+ 2003 "Internal API error")
(defconstant +api-unauthorized+ 2004 "Unauthorized")

;; AST errors (3000-3999)
(defconstant +ast-parse-error+ 3000 "AST parsing failed")
(defconstant +ast-invalid-language+ 3001 "Unsupported language")
(defconstant +ast-node-not-found+ 3002 "AST node not found")

;; File errors (4000-4999)
(defconstant +file-not-found+ 4000 "File not found")
(defconstant +file-read-error+ 4001 "File read error")
(defconstant +file-write-error+ 4002 "File write error")
(defconstant +file-permission-error+ 4003 "File permission denied")

;; Validation errors (5000-5999)
(defconstant +validation-failed+ 5000 "Validation failed")
(defconstant +validation-missing-field+ 5001 "Required field missing")
(defconstant +validation-invalid-type+ 5002 "Invalid type")
(defconstant +validation-invalid-format+ 5003 "Invalid format")

;;; Error Conditions

(define-condition hemis-error (error)
  ((code :initarg :code :reader error-code :initform 0)
   (message :initarg :message :reader error-message :initform "An error occurred")
   (details :initarg :details :reader error-details :initform nil))
  (:documentation "Base error condition for all Hemis errors")
  (:report (lambda (condition stream)
             (format stream "Hemis Error ~A: ~A"
                     (error-code condition)
                     (error-message condition))
             (when (error-details condition)
               (format stream "~%Details: ~A" (error-details condition))))))

(define-condition database-error (hemis-error)
  ()
  (:documentation "Database-related errors"))

(define-condition api-error (hemis-error)
  ()
  (:documentation "API-related errors"))

(define-condition ast-error (hemis-error)
  ()
  (:documentation "AST parsing/manipulation errors"))

(define-condition file-error (hemis-error)
  ()
  (:documentation "File I/O errors"))

(define-condition validation-error (hemis-error)
  ()
  (:documentation "Input validation errors"))

;;; Error Response Formatting

(defun make-error-response (error-code message &optional details id)
  "Create a JSON-RPC error response"
  (list :jsonrpc "2.0"
        :error (list :code error-code
                     :message message
                     :data (or details :null))
        :id (or id :null)))

(defun format-error (condition &optional id)
  "Format a Hemis error condition as a JSON-RPC error response"
  (etypecase condition
    (hemis-error
     (make-error-response (error-code condition)
                         (error-message condition)
                         (error-details condition)
                         id))
    (error
     (make-error-response +api-internal-error+
                         "Internal server error"
                         (format nil "~A" condition)
                         id))))

;;; Error Logging Helpers

(defun log-error (condition &key context)
  "Log an error with optional context"
  (format *error-output* "~&[ERROR] ~A~%" condition)
  (when context
    (format *error-output* "  Context: ~A~%" context)))

;;; Error Recovery Helpers

(defmacro with-error-handling ((error-var &key on-error default) &body body)
  "Execute body with error handling. If an error occurs, execute on-error or return default"
  `(handler-case
       (progn ,@body)
     (hemis-error (,error-var)
       ,(if on-error
            on-error
            `(progn
               (log-error ,error-var)
               ,default)))
     (error (,error-var)
       (log-error ,error-var)
       ,(if on-error
            on-error
            default))))

(defmacro with-error-response ((error-var id) &body body)
  "Execute body and return error response if an error occurs"
  `(handler-case
       (progn ,@body)
     (hemis-error (,error-var)
       (format-error ,error-var ,id))
     (error (,error-var)
       (format-error ,error-var ,id))))

;;; Validation Helpers

(defun validate-required (value field-name)
  "Validate that a required field is present"
  (when (or (null value) (equal value ""))
    (error 'validation-error
           :code +validation-missing-field+
           :message (format nil "Required field '~A' is missing" field-name)
           :details (list :field field-name))))

(defun validate-type (value expected-type field-name)
  "Validate that a value is of the expected type"
  (unless (typep value expected-type)
    (error 'validation-error
           :code +validation-invalid-type+
           :message (format nil "Field '~A' must be of type ~A" field-name expected-type)
           :details (list :field field-name
                         :expected expected-type
                         :actual (type-of value)))))

(defun validate-string-length (value min max field-name)
  "Validate that a string is within the specified length range"
  (let ((len (length value)))
    (when (or (< len min) (> len max))
      (error 'validation-error
             :code +validation-invalid-format+
             :message (format nil "Field '~A' must be between ~A and ~A characters"
                             field-name min max)
             :details (list :field field-name
                           :length len
                           :min min
                           :max max)))))

;;; Example usage:
;;;
;;; (with-error-response (e request-id)
;;;   (validate-required title "title")
;;;   (validate-type title 'string "title")
;;;   (validate-string-length title 1 200 "title")
;;;   ... perform operation ...)
