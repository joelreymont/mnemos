;;;; tools.lisp
;;;; Tool schema generation and execution for LLM integration

(in-package :hemis.llm)

;;; ----------------------------------------------------------------------------
;;; Tool Schema Generation
;;; ----------------------------------------------------------------------------

(defun generate-tool-schema (tool-definition)
  "Generate OpenAI-compatible tool schema from a Hemis tool definition.
   Converts hemis.tools tool format to OpenAI function calling format."
  ;; Tool definition structure from hemis.tools:
  ;; - name: string
  ;; - description: string
  ;; - schema: parameter schema
  (list (cons "type" "function")
        (cons "function"
              (list (cons "name" (getf tool-definition :name))
                    (cons "description" (getf tool-definition :description))
                    (cons "parameters" (getf tool-definition :schema))))))

(defun generate-tool-schemas (tool-definitions)
  "Generate schemas for multiple tools.
   Returns a list of OpenAI-compatible tool schemas."
  (mapcar #'generate-tool-schema tool-definitions))

;;; ----------------------------------------------------------------------------
;;; Common Schema Builders (Reusable via Macros)
;;; ----------------------------------------------------------------------------

(defmacro defschema (name &rest properties)
  "Macro to define a parameter schema.
   Example: (defschema search-params
              (query string :required t :description \"Search query\")
              (limit integer :description \"Max results\"))"
  (let ((prop-list
          (loop for (prop-name prop-type . options) in properties
                collect (list prop-name prop-type options))))
    `(defun ,(intern (format nil "~A-SCHEMA" name)) ()
       (list (cons "type" "object")
             (cons "properties"
                   (list ,@(mapcar
                            (lambda (prop)
                              (destructuring-bind (pname ptype opts) prop
                                `(cons ,(string-downcase (symbol-name pname))
                                       (list (cons "type" ,(string-downcase (symbol-name ptype)))
                                             ,@(when (getf opts :description)
                                                 `((cons "description" ,(getf opts :description))))))))
                            prop-list)))
             (cons "required"
                   (list ,@(mapcar
                            (lambda (prop)
                              (when (getf (third prop) :required)
                                (string-downcase (symbol-name (first prop)))))
                            (remove-if-not
                             (lambda (p) (getf (third p) :required))
                             prop-list))))))))

;;; Example schema definitions using the macro
(defschema code-search
  (query string :required t :description "Code search query")
  (file-pattern string :description "File pattern to search (e.g., '*.lisp')")
  (limit integer :description "Maximum number of results"))

(defschema symbol-lookup
  (symbol string :required t :description "Symbol name to look up")
  (scope string :description "Scope to search (file, project, global)"))

(defschema file-read
  (path string :required t :description "File path to read")
  (start-line integer :description "Starting line number")
  (end-line integer :description "Ending line number"))

;;; ----------------------------------------------------------------------------
;;; Tool Call Parsing
;;; ----------------------------------------------------------------------------

(defun parse-tool-call (tool-call-object)
  "Parse a tool call from LLM response.
   Returns a plist with :id, :name, :arguments."
  (let ((id (cdr (assoc "id" tool-call-object :test #'string=)))
        (function-obj (cdr (assoc "function" tool-call-object :test #'string=))))
    (when function-obj
      (let ((name (cdr (assoc "name" function-obj :test #'string=)))
            (arguments-str (cdr (assoc "arguments" function-obj :test #'string=))))
        (list :id id
              :name name
              :arguments (parse-tool-arguments arguments-str))))))

(defun parse-tool-arguments (arguments-string)
  "Parse tool arguments from JSON string to alist.
   TODO: Replace with proper JSON parsing when jonathan available."
  (handler-case
      (read-from-string arguments-string)
    (error (e)
      (format t "Warning: Failed to parse tool arguments: ~A~%" e)
      nil)))

;;; ----------------------------------------------------------------------------
;;; Tool Execution
;;; ----------------------------------------------------------------------------

(defun execute-tool-call (tool-call)
  "Execute a tool call and return the result.
   TOOL-CALL is a plist from parse-tool-call.
   Returns a string result suitable for sending back to LLM."
  (let* ((name (getf tool-call :name))
         (arguments (getf tool-call :arguments))
         ;; Convert alist to plist for hemis.tools:call-tool
         (args-plist (alist-to-plist arguments)))
    (handler-case
        (let ((result (call-tool-backend name args-plist)))
          (format nil "~S" result))
      (error (e)
        (format nil "Error executing tool ~A: ~A" name e)))))

(defun alist-to-plist (alist)
  "Convert an alist to a plist.
   Reusable utility function."
  (loop for (key . value) in alist
        append (list (intern (string-upcase key) :keyword) value)))

(defun plist-to-alist (plist)
  "Convert a plist to an alist.
   Reusable utility function."
  (loop for (key value) on plist by #'cddr
        collect (cons (string-downcase (symbol-name key)) value)))

(defun call-tool-backend (name args-plist)
  "Call a backend tool by name.
   TODO: This should integrate with hemis.tools package.
   For now, it's a placeholder that will be wired up later."
  (declare (ignore args-plist))
  (format nil "Tool ~A called (placeholder - integrate with hemis.tools)" name))

;;; ----------------------------------------------------------------------------
;;; Multi-Tool Execution
;;; ----------------------------------------------------------------------------

(defun execute-tool-calls (tool-calls)
  "Execute multiple tool calls and return results.
   Returns a list of tool message objects suitable for conversation."
  (mapcar (lambda (tool-call)
            (let* ((parsed (parse-tool-call tool-call))
                   (result (execute-tool-call parsed))
                   (tool-id (getf parsed :id)))
              (make-tool-message tool-id result)))
          tool-calls))

;;; ----------------------------------------------------------------------------
;;; Tool Registry Integration
;;; ----------------------------------------------------------------------------

(defun list-available-tools ()
  "List all available tools from hemis.tools.
   TODO: Integrate with hemis.tools:list-tools when package is loaded."
  ;; Placeholder - will be replaced with actual integration
  (list
   (list :name "code/search"
         :description "Search for code patterns in the codebase"
         :schema (code-search-schema))
   (list :name "symbol/lookup"
         :description "Look up a symbol definition and usage"
         :schema (symbol-lookup-schema))
   (list :name "file/read"
         :description "Read contents of a file"
         :schema (file-read-schema))))

(defun get-tools-for-llm ()
  "Get all available tools formatted for LLM.
   Returns OpenAI-compatible tool schemas."
  (generate-tool-schemas (list-available-tools)))

;;; ----------------------------------------------------------------------------
;;; Tool Call Workflow
;;; ----------------------------------------------------------------------------

(defun handle-tool-calls-in-conversation (client messages tool-calls)
  "Handle tool calls from LLM and continue conversation.
   Returns the next LLM response after executing tools."
  ;; Execute all tool calls
  (let* ((tool-results (execute-tool-calls tool-calls))
         ;; Add tool results to conversation
         (updated-messages (append messages tool-results))
         ;; Send back to LLM
         (tools (get-tools-for-llm))
         (response (chat-completion client updated-messages :tools tools)))
    response))
