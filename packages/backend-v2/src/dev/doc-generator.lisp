;;;; API Documentation Generator
;;;;
;;;; Auto-generate API documentation from source code

(defpackage #:hemis-v2/dev/doc-generator
  (:use #:cl)
  (:export #:generate-api-docs
           #:generate-openapi-spec
           #:extract-api-functions
           #:generate-markdown-docs
           #:generate-html-docs))

(in-package #:hemis-v2/dev/doc-generator)

;;; Configuration

(defparameter *api-version* "2.0.0"
  "API version for documentation")

(defparameter *api-title* "Hemis API"
  "API title")

(defparameter *api-description*
  "Hemis Second Brain API - JSON-RPC 2.0 interface for note management"
  "API description")

;;; Source Code Analysis

(defun extract-api-functions (package-name)
  "Extract all exported functions from a package"
  (let ((package (find-package package-name))
        (functions '()))

    (when package
      (do-external-symbols (sym package)
        (when (fboundp sym)
          (let ((func-doc (documentation sym 'function)))
            (push (list :name (symbol-name sym)
                       :package (package-name package)
                       :documentation func-doc
                       :lambda-list (get-lambda-list sym))
                  functions)))))

    (nreverse functions)))

(defun get-lambda-list (symbol)
  "Get lambda list for a function"
  (handler-case
      #+sbcl (sb-introspect:function-lambda-list symbol)
      #-sbcl '(&rest args)
    (error () '(&rest args))))

(defun extract-rpc-methods ()
  "Extract JSON-RPC methods from API modules"
  (let ((methods '()))

    ;; Notes API
    (push (list :method "notes.create"
               :description "Create a new note"
               :params '((:title "string" "Note title" t)
                        (:content "string" "Note content" t)
                        (:tags "array" "Tags" nil)
                        (:file_path "string" "File path" nil)
                        (:ast_node_id "string" "AST node ID" nil))
               :returns "Note object")
          methods)

    (push (list :method "notes.get"
               :description "Get note by ID"
               :params '((:id "integer" "Note ID" t))
               :returns "Note object")
          methods)

    (push (list :method "notes.update"
               :description "Update an existing note"
               :params '((:id "integer" "Note ID" t)
                        (:title "string" "Note title" nil)
                        (:content "string" "Note content" nil)
                        (:tags "array" "Tags" nil))
               :returns "Updated note object")
          methods)

    (push (list :method "notes.delete"
               :description "Delete a note"
               :params '((:id "integer" "Note ID" t))
               :returns "Success boolean")
          methods)

    (push (list :method "notes.list"
               :description "List notes with pagination"
               :params '((:limit "integer" "Maximum results" nil)
                        (:offset "integer" "Result offset" nil)
                        (:tags "array" "Filter by tags" nil))
               :returns "Array of note objects")
          methods)

    ;; Search API
    (push (list :method "search.notes"
               :description "Search notes by query"
               :params '((:query "string" "Search query" t)
                        (:limit "integer" "Maximum results" nil)
                        (:tags "array" "Filter by tags" nil))
               :returns "Array of note objects")
          methods)

    (push (list :method "search.fuzzy"
               :description "Fuzzy search with typo tolerance"
               :params '((:query "string" "Search query" t)
                        (:threshold "integer" "Levenshtein distance" nil))
               :returns "Array of note objects")
          methods)

    ;; Tags API
    (push (list :method "tags.list"
               :description "List all tags"
               :params '()
               :returns "Array of tag objects")
          methods)

    (push (list :method "tags.notes"
               :description "Get notes by tag"
               :params '((:tag "string" "Tag name" t))
               :returns "Array of note objects")
          methods)

    ;; Plugins API
    (push (list :method "plugins.list"
               :description "List installed plugins"
               :params '()
               :returns "Array of plugin objects")
          methods)

    (push (list :method "plugins.enable"
               :description "Enable a plugin"
               :params '((:name "string" "Plugin name" t))
               :returns "Success boolean")
          methods)

    (push (list :method "plugins.disable"
               :description "Disable a plugin"
               :params '((:name "string" "Plugin name" t))
               :returns "Success boolean")
          methods)

    ;; Backup API
    (push (list :method "backup.create"
               :description "Create a backup"
               :params '()
               :returns "Backup info object")
          methods)

    (push (list :method "backup.list"
               :description "List available backups"
               :params '((:limit "integer" "Maximum results" nil))
               :returns "Array of backup info objects")
          methods)

    (push (list :method "backup.restore"
               :description "Restore from backup"
               :params '((:file "string" "Backup file path" t)
                        (:verify "boolean" "Verify before restore" nil))
               :returns "Success object")
          methods)

    (nreverse methods)))

;;; OpenAPI/Swagger Generation

(defun generate-openapi-spec (&optional (output-file "openapi.json"))
  "Generate OpenAPI 3.0 specification"
  (let ((spec (make-hash-table :test 'equal)))

    ;; OpenAPI version
    (setf (gethash "openapi" spec) "3.0.0")

    ;; Info
    (let ((info (make-hash-table :test 'equal)))
      (setf (gethash "title" info) *api-title*)
      (setf (gethash "description" info) *api-description*)
      (setf (gethash "version" info) *api-version*)
      (setf (gethash "info" spec) info))

    ;; Servers
    (setf (gethash "servers" spec)
          (list (alexandria:plist-hash-table
                 '("url" "http://localhost:7777/api/v1"
                   "description" "Local development server"))))

    ;; Paths (JSON-RPC doesn't use REST paths, but we document the endpoint)
    (let ((paths (make-hash-table :test 'equal))
          (post-op (make-hash-table :test 'equal)))

      (setf (gethash "summary" post-op) "JSON-RPC 2.0 Endpoint")
      (setf (gethash "description" post-op)
           "Send JSON-RPC 2.0 requests to this endpoint")

      (let ((request-body (make-hash-table :test 'equal)))
        (setf (gethash "required" request-body) t)
        (let ((content (make-hash-table :test 'equal))
              (json-schema (make-hash-table :test 'equal)))

          (setf (gethash "type" json-schema) "object")
          (setf (gethash "required" json-schema)
               '("jsonrpc" "method" "id"))

          (setf (gethash "application/json" content)
               (alexandria:plist-hash-table `("schema" ,json-schema)))

          (setf (gethash "content" request-body) content))

        (setf (gethash "requestBody" post-op) request-body))

      (let ((path-item (make-hash-table :test 'equal)))
        (setf (gethash "post" path-item) post-op)
        (setf (gethash "/" paths) path-item))

      (setf (gethash "paths" spec) paths))

    ;; Write to file
    (with-open-file (out output-file
                        :direction :output
                        :if-exists :supersede
                        :if-does-not-exist :create)
      (format out "~A" (jonathan:to-json spec)))

    (format t "~&OpenAPI spec generated: ~A~%" output-file)
    output-file))

;;; Markdown Documentation

(defun generate-markdown-docs (&optional (output-file "API.md"))
  "Generate Markdown API documentation"
  (let ((methods (extract-rpc-methods)))

    (with-open-file (out output-file
                        :direction :output
                        :if-exists :supersede
                        :if-does-not-exist :create)

      ;; Header
      (format out "# ~A~%~%" *api-title*)
      (format out "~A~%~%" *api-description*)
      (format out "**Version:** ~A~%~%" *api-version*)

      ;; Protocol
      (format out "## Protocol~%~%")
      (format out "Hemis uses **JSON-RPC 2.0** over HTTP.~%~%")
      (format out "**Endpoint:** `POST http://localhost:7777/api/v1`~%~%")

      ;; Methods by category
      (let ((categories (group-methods-by-category methods)))
        (dolist (category '("notes" "search" "tags" "plugins" "backup"))
          (let ((category-methods (gethash category categories)))
            (when category-methods
              (format out "## ~A Methods~%~%" (string-capitalize category))

              (dolist (method category-methods)
                (write-method-doc out method))))))

      ;; Error codes
      (format out "## Error Codes~%~%")
      (format out "| Code | Message | Description |~%")
      (format out "|------|---------|-------------|~%")
      (format out "| -32700 | Parse error | Invalid JSON |~%")
      (format out "| -32600 | Invalid request | Invalid JSON-RPC |~%")
      (format out "| -32601 | Method not found | Method doesn't exist |~%")
      (format out "| -32602 | Invalid params | Invalid parameters |~%")
      (format out "| -32603 | Internal error | Server error |~%"))

    (format t "~&Markdown docs generated: ~A~%" output-file)
    output-file))

(defun group-methods-by-category (methods)
  "Group methods by category (prefix)"
  (let ((groups (make-hash-table :test 'equal)))

    (dolist (method methods)
      (let* ((method-name (getf method :method))
             (category (first (cl-ppcre:split "\\." method-name))))

        (push method (gethash category groups))))

    groups))

(defun write-method-doc (stream method)
  "Write documentation for a single method"
  (let ((method-name (getf method :method))
        (description (getf method :description))
        (params (getf method :params))
        (returns (getf method :returns)))

    ;; Method name
    (format stream "### ~A~%~%" method-name)

    ;; Description
    (format stream "~A~%~%" description)

    ;; Parameters
    (when params
      (format stream "**Parameters:**~%~%")
      (format stream "| Name | Type | Description | Required |~%")
      (format stream "|------|------|-------------|----------|~%")

      (dolist (param params)
        (destructuring-bind (name type desc required) param
          (format stream "| `~A` | ~A | ~A | ~A |~%"
                  name type desc (if required "Yes" "No")))))

    (format stream "~%")

    ;; Returns
    (format stream "**Returns:** ~A~%~%" returns)

    ;; Example
    (format stream "**Example Request:**~%~%")
    (format stream "```json~%")
    (format stream "{~%")
    (format stream "  \"jsonrpc\": \"2.0\",~%")
    (format stream "  \"method\": \"~A\",~%" method-name)
    (format stream "  \"params\": {")

    (when params
      (format stream "~%")
      (let ((required-params (remove-if-not #'fourth params)))
        (dolist (param required-params)
          (destructuring-bind (name type desc req) param
            (declare (ignore desc req))
            (format stream "    \"~A\": " name)
            (cond
              ((string= type "string") (format stream "\"value\""))
              ((string= type "integer") (format stream "123"))
              ((string= type "boolean") (format stream "true"))
              ((string= type "array") (format stream "[]")))
            (unless (eq param (car (last required-params)))
              (format stream ","))
            (format stream "~%")))))

    (format stream "  },~%")
    (format stream "  \"id\": 1~%")
    (format stream "}~%")
    (format stream "```~%~%")))

;;; HTML Documentation

(defun generate-html-docs (&optional (output-file "api.html"))
  "Generate HTML API documentation"
  (let ((methods (extract-rpc-methods)))

    (with-open-file (out output-file
                        :direction :output
                        :if-exists :supersede
                        :if-does-not-exist :create)

      ;; HTML header
      (format out "<!DOCTYPE html>~%")
      (format out "<html>~%<head>~%")
      (format out "  <meta charset=\"UTF-8\">~%")
      (format out "  <title>~A</title>~%" *api-title*)
      (format out "  <style>~%")
      (format out "    body { font-family: Arial, sans-serif; max-width: 1200px; margin: 0 auto; padding: 20px; }~%")
      (format out "    h1 { color: #333; }~%")
      (format out "    h2 { color: #666; border-bottom: 2px solid #eee; padding-bottom: 10px; }~%")
      (format out "    h3 { color: #2196F3; }~%")
      (format out "    code { background: #f5f5f5; padding: 2px 6px; border-radius: 3px; }~%")
      (format out "    pre { background: #f5f5f5; padding: 15px; border-radius: 5px; overflow-x: auto; }~%")
      (format out "    table { border-collapse: collapse; width: 100%; margin: 20px 0; }~%")
      (format out "    th, td { border: 1px solid #ddd; padding: 12px; text-align: left; }~%")
      (format out "    th { background: #2196F3; color: white; }~%")
      (format out "  </style>~%")
      (format out "</head>~%<body>~%")

      ;; Content
      (format out "<h1>~A</h1>~%" *api-title*)
      (format out "<p>~A</p>~%" *api-description*)
      (format out "<p><strong>Version:</strong> ~A</p>~%" *api-version*)

      (format out "<h2>Protocol</h2>~%")
      (format out "<p>Hemis uses <strong>JSON-RPC 2.0</strong> over HTTP.</p>~%")
      (format out "<p><strong>Endpoint:</strong> <code>POST http://localhost:7777/api/v1</code></p>~%")

      ;; Methods
      (let ((categories (group-methods-by-category methods)))
        (dolist (category '("notes" "search" "tags" "plugins" "backup"))
          (let ((category-methods (gethash category categories)))
            (when category-methods
              (format out "<h2>~A Methods</h2>~%" (string-capitalize category))

              (dolist (method category-methods)
                (write-method-html out method))))))

      ;; HTML footer
      (format out "</body>~%</html>~%"))

    (format t "~&HTML docs generated: ~A~%" output-file)
    output-file))

(defun write-method-html (stream method)
  "Write HTML documentation for a single method"
  (let ((method-name (getf method :method))
        (description (getf method :description))
        (params (getf method :params)))

    (format stream "<h3>~A</h3>~%" method-name)
    (format stream "<p>~A</p>~%" description)

    (when params
      (format stream "<table>~%")
      (format stream "<tr><th>Parameter</th><th>Type</th><th>Description</th><th>Required</th></tr>~%")

      (dolist (param params)
        (destructuring-bind (name type desc required) param
          (format stream "<tr>~%")
          (format stream "  <td><code>~A</code></td>~%" name)
          (format stream "  <td>~A</td>~%" type)
          (format stream "  <td>~A</td>~%" desc)
          (format stream "  <td>~A</td>~%" (if required "Yes" "No"))
          (format stream "</tr>~%")))

      (format stream "</table>~%"))))

;;; Main Generation Function

(defun generate-api-docs (&key (formats '(:markdown :html :openapi))
                              (output-dir "./docs/api/"))
  "Generate API documentation in multiple formats"
  (ensure-directories-exist output-dir)

  (let ((results '()))

    (when (member :markdown formats)
      (push (cons :markdown
                 (generate-markdown-docs
                  (merge-pathnames "API.md" output-dir)))
            results))

    (when (member :html formats)
      (push (cons :html
                 (generate-html-docs
                  (merge-pathnames "api.html" output-dir)))
            results))

    (when (member :openapi formats)
      (push (cons :openapi
                 (generate-openapi-spec
                  (merge-pathnames "openapi.json" output-dir)))
            results))

    (format t "~&~%API Documentation Generated:~%")
    (dolist (result results)
      (format t "  ~A: ~A~%" (car result) (cdr result)))

    results))
