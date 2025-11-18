(in-package #:hemis-v2.api)

(defvar *server* nil "HTTP server instance")
(defvar *port* 7777 "Default server port")

(defun handle-rpc-request (method params)
  "Handle a JSON-RPC request"
  (cond
    ((string= method "notes.create") (notes-create params))
    ((string= method "notes.get") (notes-get params))
    ((string= method "notes.update") (notes-update params))
    ((string= method "notes.delete") (notes-delete params))
    ((string= method "notes.list") (notes-list params))
    ((string= method "notes.backlinks") (notes-backlinks params))
    ((string= method "ast.parse") (ast-parse params))
    ((string= method "ast.nodeInfo") (ast-node-info params))
    ((string= method "tags.create") (tags-create params))
    ((string= method "tags.tree") (tags-tree params))
    ((string= method "tags.notes") (tags-notes params))
    ((string= method "search.notes") (search-notes params))
    ((string= method "search.suggestions") (search-suggestions params))
    ((string= method "plugins.list") (handle-plugins-list))
    ((string= method "plugins.info") (handle-plugins-info params))
    ((string= method "plugins.enable") (handle-plugins-enable params))
    ((string= method "plugins.disable") (handle-plugins-disable params))
    ((string= method "plugins.load") (handle-plugins-load params))
    ((string= method "plugins.reload") (handle-plugins-reload params))
    ((string= method "plugins.hooks") (handle-plugins-hooks))
    ((string= method "plugins.commands") (handle-plugins-commands))
    ((string= method "plugins.execute") (handle-plugins-execute-command params))
    ((string= method "plugins.discover") (handle-plugins-discover))
    ((string= method "plugins.config.get") (handle-plugins-config-get params))
    ((string= method "plugins.config.set") (handle-plugins-config-set params))
    (t (list :success nil :error (format nil "Unknown method: ~A" method)))))

(defun parse-json-rpc (json-string)
  "Parse a JSON-RPC request"
  (let ((request (jonathan:parse json-string :as :hash-table)))
    (values
     (gethash "method" request)
     (gethash "params" request)
     (gethash "id" request))))

(defun format-json-rpc-response (result id)
  "Format a JSON-RPC response"
  (jonathan:to-json
   (list :jsonrpc "2.0"
         :id id
         :result result)))

(defun format-json-rpc-error (error-message id)
  "Format a JSON-RPC error response"
  (jonathan:to-json
   (list :jsonrpc "2.0"
         :id id
         :error (list :code -32603
                      :message error-message))))

(defun start-server (&optional (port *port*))
  "Start the HTTP server (stub implementation)"
  (setf *port* port)
  (format t "Server would start on port ~A~%" port)
  (format t "Note: HTTP server not implemented yet. Use direct API calls.~%")
  (setf *server* t)
  t)

(defun stop-server ()
  "Stop the HTTP server"
  (when *server*
    (format t "Server stopped~%")
    (setf *server* nil))
  t)

(defun handle-request (request-string)
  "Handle a JSON-RPC request string and return a response string"
  (handler-case
      (multiple-value-bind (method params id)
          (parse-json-rpc request-string)
        (let ((result (handle-rpc-request method params)))
          (format-json-rpc-response result id)))
    (error (e)
      (format-json-rpc-error (format nil "~A" e) nil))))
