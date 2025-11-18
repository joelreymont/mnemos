(defpackage #:hemis-v2.dev.api-docs
  (:use #:cl)
  (:export
   ;; Documentation generation
   #:generate-api-docs
   #:generate-markdown-docs
   #:generate-html-docs
   #:generate-openapi-spec

   ;; Introspection
   #:list-api-methods
   #:describe-api-method
   #:get-method-signature

   ;; Documentation metadata
   #:defapi
   #:api-method))

(in-package #:hemis-v2.dev.api-docs)

;;; API Method Registry

(defparameter *api-methods* (make-hash-table :test 'equal)
  "Registry of API methods with their documentation")

(defclass api-method ()
  ((name :initarg :name :reader method-name)
   (description :initarg :description :reader method-description)
   (parameters :initarg :parameters :initform nil :reader method-parameters)
   (returns :initarg :returns :reader method-returns)
   (examples :initarg :examples :initform nil :reader method-examples)
   (errors :initarg :errors :initform nil :reader method-errors)
   (since :initarg :since :initform "0.1.0" :reader method-since)
   (deprecated :initarg :deprecated :initform nil :reader method-deprecated-p))
  (:documentation "API method documentation metadata"))

(defmacro defapi (name description &key parameters returns examples errors since deprecated)
  "Define an API method with documentation

Example:
  (defapi \"notes.create\"
    \"Create a new note\"
    :parameters '((title string required \"Note title\")
                  (content string optional \"Note content\")
                  (tags list optional \"List of tags\"))
    :returns '(note \"Created note object\")
    :examples '((request (:title \"My Note\" :content \"Content\"))
                (response (:id 1 :title \"My Note\" :content \"Content\"))))"
  `(setf (gethash ,name *api-methods*)
         (make-instance 'api-method
                        :name ,name
                        :description ,description
                        :parameters ',parameters
                        :returns ',returns
                        :examples ',examples
                        :errors ',errors
                        :since ,(or since "0.1.0")
                        :deprecated ,deprecated)))

;;; Documentation Generation

(defun list-api-methods ()
  "List all registered API methods"
  (let ((methods nil))
    (maphash (lambda (name method)
               (declare (ignore method))
               (push name methods))
             *api-methods*)
    (sort methods #'string<)))

(defun describe-api-method (method-name)
  "Get documentation for an API method"
  (gethash method-name *api-methods*))

(defun get-method-signature (method)
  "Generate method signature string"
  (format nil "~A(~{~A~^, ~})"
          (method-name method)
          (mapcar #'car (method-parameters method))))

;;; Markdown Generation

(defun format-parameter-table (parameters)
  "Format parameters as markdown table"
  (with-output-to-string (s)
    (format s "| Parameter | Type | Required | Description |~%")
    (format s "|-----------|------|----------|-------------|~%")
    (dolist (param parameters)
      (destructuring-bind (name type required desc) param
        (format s "| `~A` | ~A | ~:[No~;Yes~] | ~A |~%"
                name type (eq required 'required) desc)))))

(defun format-example (example)
  "Format example as markdown code block"
  (with-output-to-string (s)
    (format s "```json~%")
    (format s "~A~%" (jonathan:to-json example :from :alist))
    (format s "```~%")))

(defun generate-method-markdown (method)
  "Generate markdown documentation for a method"
  (with-output-to-string (s)
    (format s "### ~A~%~%" (method-name method))

    (when (method-deprecated-p method)
      (format s "> **⚠️ Deprecated:** This method is deprecated and may be removed in a future version.~%~%"))

    (format s "~A~%~%" (method-description method))

    (format s "**Since:** v~A~%~%" (method-since method))

    ;; Parameters
    (when (method-parameters method)
      (format s "#### Parameters~%~%")
      (format s "~A~%" (format-parameter-table (method-parameters method))))

    ;; Returns
    (when (method-returns method)
      (format s "#### Returns~%~%")
      (format s "~A~%~%" (second (method-returns method))))

    ;; Examples
    (when (method-examples method)
      (format s "#### Example~%~%")
      (dolist (example (method-examples method))
        (format s "**~A:**~%~%" (string-capitalize (symbol-name (car example))))
        (format s "~A~%" (format-example (cadr example)))))

    ;; Errors
    (when (method-errors method)
      (format s "#### Possible Errors~%~%")
      (dolist (error (method-errors method))
        (format s "- `~A`: ~A~%" (car error) (cadr error))))))

(defun generate-markdown-docs (&optional (output-file "API.md"))
  "Generate complete API documentation in Markdown format"
  (with-open-file (stream output-file
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (format stream "# Hemis API Documentation~%~%")
    (format stream "JSON-RPC 2.0 API for Hemis v2~%~%")
    (format stream "**Base URL:** `http://localhost:7777/api/v1`~%~%")

    (format stream "## Table of Contents~%~%")

    ;; Group methods by category
    (let ((categories (make-hash-table :test 'equal)))
      (maphash (lambda (name method)
                 (let* ((parts (cl-ppcre:split "\\." name))
                        (category (if (> (length parts) 1)
                                    (car parts)
                                    "General")))
                   (push method (gethash category categories))))
               *api-methods*)

      ;; Generate TOC
      (maphash (lambda (category methods)
                 (declare (ignore methods))
                 (format stream "- [~A](#~A)~%"
                         (string-capitalize category)
                         (string-downcase category)))
               categories)
      (format stream "~%")

      ;; Generate method documentation by category
      (maphash (lambda (category methods)
                 (format stream "## ~A~%~%" (string-capitalize category))
                 (dolist (method (sort methods #'string< :key #'method-name))
                   (write-string (generate-method-markdown method) stream)
                   (format stream "---~%~%")))
               categories)))

  (hemis-v2.logging:log-info (format nil "API documentation generated: ~A" output-file))
  output-file)

;;; HTML Generation

(defun generate-html-docs (&optional (output-file "api.html"))
  "Generate HTML API documentation"
  (with-open-file (stream output-file
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (cl-who:with-html-output (stream nil :prologue t :indent t)
      (:html
       (:head
        (:meta :charset "utf-8")
        (:meta :name "viewport" :content "width=device-width, initial-scale=1")
        (:title "Hemis API Documentation")
        (:style :type "text/css"
                "body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif; max-width: 900px; margin: 40px auto; padding: 0 20px; line-height: 1.6; }
                 h1 { border-bottom: 3px solid #4F46E5; padding-bottom: 10px; }
                 h2 { margin-top: 40px; color: #4F46E5; }
                 h3 { margin-top: 30px; background: #F3F4F6; padding: 10px; border-left: 4px solid #4F46E5; }
                 code { background: #F3F4F6; padding: 2px 6px; border-radius: 3px; font-size: 0.9em; }
                 pre { background: #1F2937; color: #F9FAFB; padding: 15px; border-radius: 5px; overflow-x: auto; }
                 table { border-collapse: collapse; width: 100%; margin: 20px 0; }
                 th, td { border: 1px solid #E5E7EB; padding: 10px; text-align: left; }
                 th { background: #F3F4F6; font-weight: 600; }
                 .deprecated { background: #FEE2E2; border-left: 4px solid #EF4444; padding: 10px; margin: 10px 0; }"))
       (:body
        (:h1 "Hemis API Documentation")
        (:p "JSON-RPC 2.0 API for Hemis v2")
        (:p (:strong "Base URL: ") (:code "http://localhost:7777/api/v1"))

        ;; Method documentation
        (maphash (lambda (name method)
                   (cl-who:htm
                    (:h3 (cl-who:str name))
                    (when (method-deprecated-p method)
                      (cl-who:htm
                       (:div :class "deprecated"
                             "⚠️ Deprecated: This method may be removed in a future version.")))
                    (:p (cl-who:str (method-description method)))
                    (:p (:em "Since: v" (cl-who:str (method-since method))))

                    ;; Parameters table
                    (when (method-parameters method)
                      (cl-who:htm
                       (:h4 "Parameters")
                       (:table
                        (:thead
                         (:tr (:th "Parameter") (:th "Type") (:th "Required") (:th "Description")))
                        (:tbody
                         (dolist (param (method-parameters method))
                           (destructuring-bind (pname type required desc) param
                             (cl-who:htm
                              (:tr
                               (:td (:code (cl-who:str pname)))
                               (:td (cl-who:str type))
                               (:td (cl-who:str (if (eq required 'required) "Yes" "No")))
                               (:td (cl-who:str desc))))))))))

                    ;; Returns
                    (when (method-returns method)
                      (cl-who:htm
                       (:h4 "Returns")
                       (:p (cl-who:str (second (method-returns method))))))

                    ;; Examples
                    (when (method-examples method)
                      (cl-who:htm
                       (:h4 "Example")
                       (dolist (example (method-examples method))
                         (cl-who:htm
                          (:p (:strong (cl-who:str (string-capitalize (symbol-name (car example))))))
                          (:pre (:code (cl-who:str (jonathan:to-json (cadr example) :from :alist))))))))))
                 *api-methods*)))))

  (hemis-v2.logging:log-info (format nil "HTML documentation generated: ~A" output-file))
  output-file)

;;; OpenAPI/Swagger Specification

(defun generate-openapi-spec (&optional (output-file "openapi.json"))
  "Generate OpenAPI 3.0 specification"
  (let ((spec
          (list
           :openapi "3.0.0"
           :info (list :title "Hemis API"
                      :version "0.1.0"
                      :description "Second brain for code with semantic notes")
           :servers (list (list :url "http://localhost:7777/api/v1"))
           :paths (let ((paths nil))
                   (maphash (lambda (name method)
                              (declare (ignore name method))
                              ;; TODO: Convert JSON-RPC methods to REST paths
                              )
                            *api-methods*)
                   paths))))

    (with-open-file (stream output-file
                            :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
      (write-string (jonathan:to-json spec :from :alist) stream))

    (hemis-v2.logging:log-info (format nil "OpenAPI spec generated: ~A" output-file))
    output-file))

(defun generate-api-docs (&key (formats '(:markdown :html)))
  "Generate API documentation in multiple formats"
  (let ((files nil))
    (when (member :markdown formats)
      (push (generate-markdown-docs) files))
    (when (member :html formats)
      (push (generate-html-docs) files))
    (when (member :openapi formats)
      (push (generate-openapi-spec) files))
    files))

;;; Register Core API Methods

(defapi "notes.create"
  "Create a new note"
  :parameters ((title string required "Note title")
               (content string optional "Note content")
               (tags list optional "List of tag strings"))
  :returns (note "Created note object with id, title, content, created_at")
  :examples ((request (:title "My Note" :content "This is the content"))
             (response (:id 1 :title "My Note" :content "This is the content"
                       :created--at "2024-01-01T12:00:00Z")))
  :errors ((1000 "Database error")
           (5000 "Validation failed")))

(defapi "notes.get"
  "Get a note by ID"
  :parameters ((id integer required "Note ID"))
  :returns (note "Note object or null if not found")
  :examples ((request (:id 1))
             (response (:id 1 :title "My Note" :content "Content"))))

(defapi "notes.update"
  "Update an existing note"
  :parameters ((id integer required "Note ID")
               (title string optional "New title")
               (content string optional "New content")
               (tags list optional "New tags"))
  :returns (note "Updated note object")
  :examples ((request (:id 1 :title "Updated Title"))
             (response (:id 1 :title "Updated Title"))))

(defapi "notes.delete"
  "Delete a note"
  :parameters ((id integer required "Note ID"))
  :returns (boolean "true if deleted, false if not found")
  :examples ((request (:id 1))
             (response t)))

(defapi "notes.search"
  "Search notes by text query"
  :parameters ((query string required "Search query")
               (limit integer optional "Maximum results (default: 50)")
               (offset integer optional "Result offset (default: 0)"))
  :returns (list "Array of matching note objects")
  :examples ((request (:query "TODO" :limit 10))
             (response ((:id 1 :title "Note 1") (:id 2 :title "Note 2")))))

(defapi "ast.parse"
  "Parse a file and return AST"
  :parameters ((file--path string required "Path to file to parse"))
  :returns (ast "Abstract syntax tree object")
  :examples ((request (:file--path "/path/to/file.js"))
             (response (:type :file :language :javascript))))

(defapi "tags.create"
  "Create a new tag"
  :parameters ((name string required "Tag name")
               (parent string optional "Parent tag name for hierarchy"))
  :returns (tag "Created tag object")
  :examples ((request (:name "project/backend"))
             (response (:name "project/backend" :parent "project"))))

;;; Example usage:
;;;
;;; ;; Generate all documentation
;;; (generate-api-docs)
;;;
;;; ;; Generate specific format
;;; (generate-markdown-docs "docs/API.md")
;;; (generate-html-docs "docs/api.html")
;;;
;;; ;; List all API methods
;;; (list-api-methods)
;;; ; => ("ast.parse" "notes.create" "notes.delete" ...)
;;;
;;; ;; Describe a method
;;; (describe-api-method "notes.create")
