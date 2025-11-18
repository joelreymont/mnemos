;;;; registry.lisp
;;;; Tool registry for Hemis

(in-package :hemis.tools)

;;; ----------------------------------------------------------------------------
;;; Tool Structure
;;; ----------------------------------------------------------------------------

(defstruct tool-definition
  "Definition of a tool that can be called."
  (name "" :type string)
  (description "" :type string)
  (schema nil :type list)  ; JSON Schema for arguments
  (handler nil :type (or null function)))

;;; ----------------------------------------------------------------------------
;;; Tool Registry
;;; ----------------------------------------------------------------------------

(defparameter *tools* (make-hash-table :test 'equal)
  "Registry of available tools.")

(defun register-tool (name description schema handler)
  "Register a new tool."
  (setf (gethash name *tools*)
        (make-tool-definition :name name
                              :description description
                              :schema schema
                              :handler handler))
  (log-info "Registered tool: ~A" name))

(defun get-tool (name)
  "Get a tool by name."
  (gethash name *tools*))

(defun list-tools ()
  "List all registered tools."
  (loop for tool being the hash-values of *tools*
        collect tool))

(defun call-tool (name args)
  "Call a tool with the given arguments.
   Args should be a plist of keyword arguments."
  (let ((tool (get-tool name)))
    (if tool
        (handler-case
            (let ((result (funcall (tool-definition-handler tool) args)))
              (list :ok t :result result))
          (error (e)
            (log-error "Tool ~A failed: ~A" name e)
            (list :ok nil :error (princ-to-string e))))
        (progn
          (log-error "Tool not found: ~A" name)
          (list :ok nil :error (format nil "Tool not found: ~A" name))))))

;;; ----------------------------------------------------------------------------
;;; Tool Helpers
;;; ----------------------------------------------------------------------------

(defmacro deftool (name (args-sym) description schema &body body)
  "Define and register a tool."
  `(register-tool ,name
                  ,description
                  ,schema
                  (lambda (,args-sym)
                    (declare (ignorable ,args-sym))
                    ,@body)))
