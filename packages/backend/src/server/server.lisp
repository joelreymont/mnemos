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
  "Start the Hemis JSON-RPC server.
   This is a simplified version that will be enhanced with proper HTTP server
   (hunchentoot or similar) when dependencies are available."
  (when (server-running-p)
    (log-error "Server already running")
    (return-from start-server nil))

  (log-info "Starting Hemis server on ~A:~A" host port)

  ;; TODO: Start actual HTTP server here
  ;; For now, just set a flag
  (setf *server* t)

  (log-info "Server started (placeholder mode)")
  t)

(defun stop-server ()
  "Stop the Hemis JSON-RPC server."
  (unless (server-running-p)
    (log-error "Server not running")
    (return-from stop-server nil))

  (log-info "Stopping Hemis server")

  ;; TODO: Stop actual HTTP server here
  (setf *server* nil)

  (log-info "Server stopped")
  t)

;;; ----------------------------------------------------------------------------
;;; HTTP Request Handling (Placeholder)
;;; ----------------------------------------------------------------------------

(defun handle-http-request (body)
  "Handle an HTTP request containing a JSON-RPC payload.
   This is a placeholder until we integrate a real HTTP server."
  (process-request body))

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
