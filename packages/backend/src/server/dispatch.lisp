;;;; dispatch.lisp
;;;; Request dispatching for Hemis JSON-RPC server

(in-package :hemis.server)

;;; ----------------------------------------------------------------------------
;;; Request Parsing
;;; ----------------------------------------------------------------------------

(defun parse-json-rpc-request (json-string)
  "Parse a JSON-RPC request string.
   Returns an alist representation.
   TODO: Replace with proper Jonathan parsing when available."
  ;; This is a placeholder - in real use, we'd use Jonathan
  (handler-case
      (read-from-string json-string)
    (error (e)
      (log-error "Failed to parse JSON request: ~A" e)
      nil)))

(defun validate-json-rpc-request (request)
  "Validate a JSON-RPC request."
  (and request
       (listp request)
       (string= (cdr (assoc "jsonrpc" request :test #'string=)) "2.0")
       (assoc "method" request :test #'string=)
       (assoc "id" request :test #'string=)))

;;; ----------------------------------------------------------------------------
;;; Request Handling
;;; ----------------------------------------------------------------------------

(defun handle-request (request)
  "Handle a JSON-RPC request and return a response."
  (unless (validate-json-rpc-request request)
    (return-from handle-request
      (make-error-response nil -32600 "Invalid Request")))

  (let* ((id (cdr (assoc "id" request :test #'string=)))
         (method (cdr (assoc "method" request :test #'string=)))
         (params (cdr (assoc "params" request :test #'string=)))
         (handler (get-handler method)))

    (log-info "Handling request: ~A (id: ~A)" method id)

    (if handler
        (handler-case
            (let ((result (funcall handler params)))
              (make-response id result))
          (error (e)
            (log-error "Handler error for ~A: ~A" method e)
            (make-error-response id -32603
                                 (format nil "Internal error: ~A" e))))
        (progn
          (log-error "Method not found: ~A" method)
          (make-error-response id -32601
                               (format nil "Method not found: ~A" method))))))

;;; ----------------------------------------------------------------------------
;;; Response Encoding
;;; ----------------------------------------------------------------------------

(defun encode-json-response (response)
  "Encode a response as JSON string.
   TODO: Replace with proper Jonathan encoding when available."
  ;; This is a placeholder - in real use, we'd use Jonathan
  (format nil "~S" response))

;;; ----------------------------------------------------------------------------
;;; Request/Response Cycle
;;; ----------------------------------------------------------------------------

(defun process-request (json-string)
  "Process a JSON-RPC request string and return a JSON response string."
  (let* ((request (parse-json-rpc-request json-string))
         (response (handle-request request)))
    (encode-json-response response)))
