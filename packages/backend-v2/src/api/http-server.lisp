(in-package #:hemis-v2.api)

(defvar *acceptor* nil "HTTP server acceptor")
(defvar *default-port* 7777 "Default HTTP port")

(defclass hemis-acceptor (hunchentoot:easy-acceptor)
  ()
  (:documentation "Custom acceptor for Hemis API server"))

(defmethod hunchentoot:acceptor-dispatch-request ((acceptor hemis-acceptor) request)
  (handler-case
      (call-next-method)
    (error (e)
      (format nil "Server error: ~A" e))))

(hunchentoot:define-easy-handler (api-handler :uri "/api") ()
  (setf (hunchentoot:content-type*) "application/json")
  (setf (hunchentoot:header-out "Access-Control-Allow-Origin") "*")
  (setf (hunchentoot:header-out "Access-Control-Allow-Methods") "POST, GET, OPTIONS")
  (setf (hunchentoot:header-out "Access-Control-Allow-Headers") "Content-Type")

  (when (eq (hunchentoot:request-method*) :OPTIONS)
    (return-from api-handler ""))

  (let ((body (hunchentoot:raw-post-data :force-text t)))
    (if body
        (handle-request body)
        (jonathan:to-json
         (list :jsonrpc "2.0"
               :error (list :code -32700
                           :message "Parse error: Empty request body")
               :id nil)))))

(hunchentoot:define-easy-handler (health-check :uri "/health") ()
  (setf (hunchentoot:content-type*) "application/json")
  (jonathan:to-json (list :status "ok" :timestamp (get-universal-time))))

(defun start-http-server (&key (port *default-port*) (database-path "hemis.db"))
  "Start the HTTP server"
  (when *acceptor*
    (format t "Server already running on port ~A~%" (hunchentoot:acceptor-port *acceptor*))
    (return-from start-http-server *acceptor*))

  (format t "Initializing database at ~A...~%" database-path)
  (hemis-v2.notes:init-database database-path)

  (format t "Starting HTTP server on port ~A...~%" port)
  (setf *acceptor* (make-instance 'hemis-acceptor :port port))
  (hunchentoot:start *acceptor*)

  (format t "~%Hemis v2 API Server~%")
  (format t "===================~%")
  (format t "Port: ~A~%" port)
  (format t "Database: ~A~%" database-path)
  (format t "~%Endpoints:~%")
  (format t "  POST /api       - JSON-RPC API~%")
  (format t "  GET  /health    - Health check~%")
  (format t "~%Server ready!~%~%")

  *acceptor*)

(defun stop-http-server ()
  "Stop the HTTP server"
  (when *acceptor*
    (hunchentoot:stop *acceptor*)
    (setf *acceptor* nil)
    (hemis-v2.notes:close-database)
    (format t "Server stopped~%"))
  t)

(defun restart-http-server (&key (port *default-port*) (database-path "hemis.db"))
  "Restart the HTTP server"
  (stop-http-server)
  (sleep 1)
  (start-http-server :port port :database-path database-path))
