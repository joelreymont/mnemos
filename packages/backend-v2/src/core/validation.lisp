(defpackage #:hemis-v2.core.validation
  (:use #:cl)
  (:import-from #:hemis-v2.core.errors
                #:validation-error
                #:+validation-failed+
                #:+validation-type-error+
                #:+validation-range-error+
                #:+validation-format-error+)
  (:export
   ;; Validation functions
   #:validate-string
   #:validate-integer
   #:validate-boolean
   #:validate-list
   #:validate-enum
   #:validate-path
   #:validate-email

   ;; String validators
   #:validate-non-empty
   #:validate-length
   #:validate-pattern
   #:validate-no-special-chars

   ;; Sanitization
   #:sanitize-string
   #:sanitize-path
   #:sanitize-sql
   #:sanitize-html

   ;; Compound validators
   #:validate-note-title
   #:validate-note-content
   #:validate-tag-name
   #:validate-file-path
   #:validate-search-query

   ;; Validation helpers
   #:with-validation
   #:validation-error-p))

(in-package #:hemis-v2.core.validation)

;;; Validation Error Handling

(defun validation-failed (message &key field value)
  "Signal a validation error"
  (error 'validation-error
         :code +validation-failed+
         :message message
         :details (list :field field :value value)))

(defun validation-error-p (condition)
  "Check if a condition is a validation error"
  (typep condition 'validation-error))

(defmacro with-validation (&body body)
  "Execute body and handle validation errors"
  `(handler-case
       (progn ,@body)
     (validation-error (e)
       (format *error-output* "Validation error: ~A~%" e)
       nil)))

;;; Basic Type Validators

(defun validate-string (value &key field max-length min-length pattern allow-empty)
  "Validate that value is a string and meets constraints"
  (unless (stringp value)
    (validation-failed (format nil "~A must be a string" (or field "Value"))
                      :field field :value value))

  (let ((len (length value)))
    ;; Check if empty
    (when (and (zerop len) (not allow-empty))
      (validation-failed (format nil "~A cannot be empty" (or field "Value"))
                        :field field :value value))

    ;; Check length
    (when (and min-length (< len min-length))
      (validation-failed (format nil "~A must be at least ~D characters" (or field "Value") min-length)
                        :field field :value value))

    (when (and max-length (> len max-length))
      (validation-failed (format nil "~A must be at most ~D characters" (or field "Value") max-length)
                        :field field :value value))

    ;; Check pattern
    (when (and pattern (not (cl-ppcre:scan pattern value)))
      (validation-failed (format nil "~A has invalid format" (or field "Value"))
                        :field field :value value)))

  value)

(defun validate-integer (value &key field min max)
  "Validate that value is an integer within range"
  (unless (integerp value)
    (validation-failed (format nil "~A must be an integer" (or field "Value"))
                      :field field :value value))

  (when (and min (< value min))
    (validation-failed (format nil "~A must be at least ~D" (or field "Value") min)
                      :field field :value value))

  (when (and max (> value max))
    (validation-failed (format nil "~A must be at most ~D" (or field "Value") max)
                      :field field :value value))

  value)

(defun validate-boolean (value &key field)
  "Validate that value is a boolean"
  (unless (or (eq value t) (eq value nil))
    (validation-failed (format nil "~A must be a boolean" (or field "Value"))
                      :field field :value value))
  value)

(defun validate-list (value &key field min-length max-length element-validator)
  "Validate that value is a list and meets constraints"
  (unless (listp value)
    (validation-failed (format nil "~A must be a list" (or field "Value"))
                      :field field :value value))

  (let ((len (length value)))
    (when (and min-length (< len min-length))
      (validation-failed (format nil "~A must have at least ~D elements" (or field "Value") min-length)
                        :field field :value value))

    (when (and max-length (> len max-length))
      (validation-failed (format nil "~A must have at most ~D elements" (or field "Value") max-length)
                        :field field :value value)))

  ;; Validate each element
  (when element-validator
    (dolist (element value)
      (funcall element-validator element)))

  value)

(defun validate-enum (value valid-values &key field)
  "Validate that value is one of the valid values"
  (unless (member value valid-values :test #'equal)
    (validation-failed (format nil "~A must be one of: ~{~A~^, ~}" (or field "Value") valid-values)
                      :field field :value value))
  value)

;;; String Validators

(defun validate-non-empty (value &key field)
  "Validate that string is not empty"
  (validate-string value :field field :allow-empty nil))

(defun validate-length (value min max &key field)
  "Validate string length"
  (validate-string value :field field :min-length min :max-length max))

(defun validate-pattern (value pattern &key field)
  "Validate string matches pattern"
  (validate-string value :field field :pattern pattern))

(defun validate-no-special-chars (value &key field)
  "Validate string contains no special characters (only alphanumeric, spaces, hyphens, underscores)"
  (validate-string value :field field :pattern "^[a-zA-Z0-9 _-]+$"))

;;; Path Validators

(defun validate-path (value &key field must-exist check-readable check-writable)
  "Validate file system path"
  (validate-string value :field field)

  ;; Check for path traversal attacks
  (when (or (search ".." value)
            (search "~" value)
            (and (> (length value) 0) (char= (char value 0) #\/)))
    (validation-failed (format nil "~A contains invalid path characters" (or field "Path"))
                      :field field :value value))

  ;; Check if exists
  (when must-exist
    (unless (probe-file value)
      (validation-failed (format nil "~A does not exist" (or field "Path"))
                        :field field :value value)))

  ;; Check readable
  (when (and check-readable (probe-file value))
    (handler-case
        (with-open-file (stream value :direction :input)
          (declare (ignore stream)))
      (error ()
        (validation-failed (format nil "~A is not readable" (or field "Path"))
                          :field field :value value))))

  ;; Check writable
  (when (and check-writable (probe-file value))
    (handler-case
        (with-open-file (stream value :direction :output :if-exists :append)
          (declare (ignore stream)))
      (error ()
        (validation-failed (format nil "~A is not writable" (or field "Path"))
                          :field field :value value))))

  value)

(defun validate-email (value &key field)
  "Validate email address format"
  (validate-string value
                  :field field
                  :pattern "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$"))

;;; Sanitization Functions

(defun sanitize-string (value &key max-length trim remove-control-chars)
  "Sanitize a string by removing/replacing dangerous characters"
  (when (null value)
    (return-from sanitize-string ""))

  (let ((result value))
    ;; Trim whitespace
    (when trim
      (setf result (string-trim '(#\Space #\Tab #\Newline #\Return) result)))

    ;; Remove control characters
    (when remove-control-chars
      (setf result (remove-if (lambda (c)
                               (let ((code (char-code c)))
                                 (and (< code 32) (not (member code '(9 10 13))))))
                             result)))

    ;; Truncate to max length
    (when (and max-length (> (length result) max-length))
      (setf result (subseq result 0 max-length)))

    result))

(defun sanitize-path (value)
  "Sanitize a file path by removing dangerous characters"
  (when (null value)
    (return-from sanitize-path ""))

  ;; Remove path traversal attempts and absolute paths
  (let ((result value))
    (setf result (cl-ppcre:regex-replace-all "\\.\\." result ""))
    (setf result (cl-ppcre:regex-replace-all "~" result ""))
    (when (and (> (length result) 0) (char= (char result 0) #\/))
      (setf result (subseq result 1)))
    result))

(defun sanitize-sql (value)
  "Sanitize SQL input by escaping single quotes"
  (when (null value)
    (return-from sanitize-sql ""))
  (cl-ppcre:regex-replace-all "'" value "''"))

(defun sanitize-html (value)
  "Sanitize HTML by escaping dangerous characters"
  (when (null value)
    (return-from sanitize-html ""))

  (let ((result value))
    (setf result (cl-ppcre:regex-replace-all "&" result "&amp;"))
    (setf result (cl-ppcre:regex-replace-all "<" result "&lt;"))
    (setf result (cl-ppcre:regex-replace-all ">" result "&gt;"))
    (setf result (cl-ppcre:regex-replace-all "\"" result "&quot;"))
    (setf result (cl-ppcre:regex-replace-all "'" result "&#x27;"))
    result))

;;; Domain-Specific Validators

(defun validate-note-title (title)
  "Validate a note title"
  (validate-string title
                  :field "Note title"
                  :min-length 1
                  :max-length 500
                  :allow-empty nil)
  (sanitize-string title :max-length 500 :trim t :remove-control-chars t))

(defun validate-note-content (content)
  "Validate note content"
  (validate-string content
                  :field "Note content"
                  :max-length 1048576  ; 1 MB max
                  :allow-empty t)
  (sanitize-string content :max-length 1048576 :trim t))

(defun validate-tag-name (tag)
  "Validate a tag name"
  (validate-string tag
                  :field "Tag name"
                  :min-length 1
                  :max-length 100
                  :pattern "^[a-zA-Z0-9._/-]+$"
                  :allow-empty nil)
  (sanitize-string tag :max-length 100 :trim t))

(defun validate-file-path (path)
  "Validate a file path for note attachment"
  (validate-path path
                :field "File path"
                :must-exist nil
                :check-readable nil
                :check-writable nil)
  (sanitize-path path))

(defun validate-search-query (query)
  "Validate a search query"
  (validate-string query
                  :field "Search query"
                  :min-length 1
                  :max-length 1000
                  :allow-empty nil)
  (sanitize-string query :max-length 1000 :trim t :remove-control-chars t))

;;; Example usage:
;;;
;;; ;; Validate individual values
;;; (validate-string "Hello" :max-length 10)  ; => "Hello"
;;; (validate-integer 42 :min 0 :max 100)      ; => 42
;;;
;;; ;; Validate with error handling
;;; (with-validation
;;;   (validate-email "invalid-email"))         ; => NIL (prints error)
;;;
;;; ;; Domain-specific validation
;;; (validate-note-title "My Note")            ; => "My Note"
;;; (validate-tag-name "project/backend")      ; => "project/backend"
;;;
;;; ;; Sanitization
;;; (sanitize-string "  Hello  " :trim t)      ; => "Hello"
;;; (sanitize-html "<script>alert('xss')</script>")  ; => "&lt;script&gt;..."
