;;;; utils.lisp
;;;; Utility functions for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; String Utilities
;;; ----------------------------------------------------------------------------

(defun ensure-string (obj)
  "Convert OBJ to a string."
  (typecase obj
    (string obj)
    (symbol (symbol-name obj))
    (t (princ-to-string obj))))

(defun ensure-keyword (obj)
  "Convert OBJ to a keyword."
  (typecase obj
    (keyword obj)
    (symbol (intern (symbol-name obj) :keyword))
    (string (intern (string-upcase obj) :keyword))
    (t (intern (princ-to-string obj) :keyword))))

(defun string-empty-p (str)
  "Check if a string is empty or nil."
  (or (null str)
      (and (stringp str)
           (zerop (length str)))))

(defun join-strings (strings &optional (separator " "))
  "Join a list of strings with a separator."
  (format nil (concatenate 'string "~{~A~^" separator "~}") strings))

(defun split-string (string separator)
  "Split a string by separator."
  (uiop:split-string string :separator separator))

(defun safe-read-from-string (string &optional default)
  "Safely read from string, returning DEFAULT on error."
  (handler-case
      (read-from-string string)
    (error ()
      default)))

;;; ----------------------------------------------------------------------------
;;; File Utilities
;;; ----------------------------------------------------------------------------

(defun file-exists-p (path)
  "Check if a file exists."
  (and path (uiop:file-exists-p path)))

(defun directory-exists-p (path)
  "Check if a directory exists."
  (and path (uiop:directory-exists-p path)))

(defun ensure-directory-exists (path)
  "Ensure a directory exists, creating it if necessary."
  (uiop:ensure-all-directories-exist path))

(defun relative-path (path base)
  "Get the relative path from BASE to PATH."
  (uiop:enough-pathname path base))

(defun absolute-path (path)
  "Convert path to absolute path."
  (uiop:ensure-absolute-pathname path))

(defun normalize-path (path)
  "Normalize a file path."
  (namestring (uiop:ensure-pathname path)))

;;; ----------------------------------------------------------------------------
;;; Hash Table Utilities
;;; ----------------------------------------------------------------------------

(defun make-string-hash-table (&optional (size 100))
  "Create a hash table with string keys."
  (make-hash-table :test 'equal :size size))

(defun hash-keys (hash-table)
  "Get all keys from a hash table."
  (loop for key being the hash-keys of hash-table
        collect key))

(defun hash-values (hash-table)
  "Get all values from a hash table."
  (loop for value being the hash-values of hash-table
        collect value))

;;; ----------------------------------------------------------------------------
;;; Time Utilities
;;; ----------------------------------------------------------------------------

(defun timestamp ()
  "Get current Unix timestamp."
  (get-universal-time))

(defun format-timestamp (timestamp &optional (format :iso8601))
  "Format a Unix timestamp."
  (declare (ignore format))  ; TODO: Implement different formats
  (multiple-value-bind (sec min hour date month year)
      (decode-universal-time timestamp 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
            year month date hour min sec)))

;;; ----------------------------------------------------------------------------
;;; Collection Utilities
;;; ----------------------------------------------------------------------------

(defun filter (predicate list)
  "Filter a list by predicate."
  (remove-if-not predicate list))

(defun find-if-let (predicate list)
  "Find first element matching predicate and return it."
  (find-if predicate list))

(defun group-by (key-fn list)
  "Group list elements by key function."
  (let ((groups (make-string-hash-table)))
    (dolist (item list)
      (let ((key (funcall key-fn item)))
        (push item (gethash key groups))))
    groups))

;;; ----------------------------------------------------------------------------
;;; ID Generation
;;; ----------------------------------------------------------------------------

(defun generate-id (&optional (prefix "hemis"))
  "Generate a unique ID."
  (format nil "~A-~A-~A"
          prefix
          (timestamp)
          (random 1000000)))

;;; ----------------------------------------------------------------------------
;;; Safe Operations
;;; ----------------------------------------------------------------------------

(defmacro ignoring-errors (&body body)
  "Execute body, ignoring all errors."
  `(handler-case
       (progn ,@body)
     (error () nil)))

(defmacro with-safe-io ((stream path &key (direction :input) (if-does-not-exist nil)) &body body)
  "Safely perform I/O operations."
  `(handler-case
       (with-open-file (,stream ,path
                               :direction ,direction
                               :if-does-not-exist ,if-does-not-exist
                               :external-format :utf-8)
         ,@body)
     (error (e)
       (log-error "I/O error on ~A: ~A" ,path e)
       nil)))
