;;;; server.lisp
;;;; HTTP server for Hemis JSON-RPC API

(in-package :hemis.server)

;;; ----------------------------------------------------------------------------
;;; Server State
;;; ----------------------------------------------------------------------------

(defparameter *server* nil
  "The running HTTP server instance.")

(defparameter *default-port* 7777
  "Default port for the Hemis server.")

(defparameter *default-host* "127.0.0.1"
  "Default host for the Hemis server.")

;;; ----------------------------------------------------------------------------
;;; Server Control
;;; ----------------------------------------------------------------------------

(defun server-running-p ()
  "Check if the server is running."
  (not (null *server*)))

(defun start-server (&key (port *default-port*) (host *default-host*))
  "Start the Hemis JSON-RPC server using Hunchentoot."
  (when (server-running-p)
    (log-error "Server already running")
    (return-from start-server nil))

  (log-info "Starting Hemis server on ~A:~A" host port)

  ;; Initialize database
  (hemis.storage:initialize-db)

  ;; Register API handlers
  (register-notes-handlers)
  (register-files-handlers)
  (register-ast-handlers)

  ;; Create and start Hunchentoot acceptor
  (setf *server* (make-instance 'hunchentoot:easy-acceptor
                                :port port
                                :address host
                                :document-root nil))

  ;; Define dispatch handlers
  (setf hunchentoot:*dispatch-table*
        (list (hunchentoot:create-prefix-dispatcher "/health" 'handle-health)
              (hunchentoot:create-prefix-dispatcher "/api/" 'handle-api-request)))

  ;; Start the acceptor
  (hunchentoot:start *server*)

  (log-info "Server started successfully on http://~A:~A" host port)
  t)

(defun stop-server ()
  "Stop the Hemis JSON-RPC server."
  (unless (server-running-p)
    (log-error "Server not running")
    (return-from stop-server nil))

  (log-info "Stopping Hemis server")

  ;; Stop Hunchentoot acceptor
  (when *server*
    (hunchentoot:stop *server*)
    (setf *server* nil))

  (log-info "Server stopped")
  t)

;;; ----------------------------------------------------------------------------
;;; HTTP Request Handlers
;;; ----------------------------------------------------------------------------

(defun add-cors-headers ()
  "Add CORS headers to allow cross-origin requests."
  (setf (hunchentoot:header-out "Access-Control-Allow-Origin") "*")
  (setf (hunchentoot:header-out "Access-Control-Allow-Methods") "GET, POST, OPTIONS")
  (setf (hunchentoot:header-out "Access-Control-Allow-Headers") "Content-Type"))

(defun handle-health ()
  "Handle health check requests."
  (add-cors-headers)
  (setf (hunchentoot:content-type*) "application/json")
  (jonathan:to-json (list :|status| "ok"
                         :|uptime| (get-universal-time)
                         :|version| "0.1.0")))

(defun handle-api-request ()
  "Handle JSON-RPC API requests."
  (add-cors-headers)
  (setf (hunchentoot:content-type*) "application/json")

  ;; Handle OPTIONS preflight request
  (when (eq (hunchentoot:request-method*) :OPTIONS)
    (return-from handle-api-request ""))

  (let ((body (hunchentoot:raw-post-data :force-text t)))
    (if body
        (handler-case
            (process-request body)
          (error (e)
            (log-error "Error processing request: ~A" e)
            (jonathan:to-json (list :|jsonrpc| "2.0"
                                   :|error| (list :|code| -32603
                                                 :|message| (format nil "Internal error: ~A" e))
                                   :|id| :null))))
        (jonathan:to-json (list :|jsonrpc| "2.0"
                               :|error| (list :|code| -32600
                                             :|message| "Invalid Request")
                               :|id| :null)))))

;;; ----------------------------------------------------------------------------
;;; Development/Testing Server
;;; ----------------------------------------------------------------------------

(defun repl-server ()
  "Simple REPL-based server for testing.
   Read JSON-RPC requests from standard input and write responses to standard output."
  (log-info "Starting REPL server (for testing)")
  (loop
    (format t "~%> ")
    (force-output)
    (let ((line (read-line *standard-input* nil nil)))
      (when (or (null line)
                (string= line "quit")
                (string= line "exit"))
        (return))
      (let ((response (process-request line)))
        (format t "~A~%" response)
        (force-output)))))

;;; ----------------------------------------------------------------------------
;;; Server Info
;;; ----------------------------------------------------------------------------

(defun server-info ()
  "Get information about the server."
  (list :running (server-running-p)
        :port *default-port*
        :host *default-host*))
