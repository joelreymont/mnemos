(in-package #:hemis-v2.api)

(defvar *acceptor* nil "HTTP server acceptor")
(defvar *default-port* 7777 "Default HTTP port")
(defvar *static-dir* nil "Directory for static files")

(defclass hemis-acceptor (hunchentoot:easy-acceptor)
  ()
  (:documentation "Custom acceptor for Hemis API server"))

(defmethod hunchentoot:acceptor-dispatch-request ((acceptor hemis-acceptor) request)
  (handler-case
      (progn
        ;; Try static file serving first if static-dir is set
        (when *static-dir*
          (let ((path (hunchentoot:script-name request)))
            (when (serve-static-file path)
              (return-from hunchentoot:acceptor-dispatch-request nil))))
        ;; Otherwise use default routing
        (call-next-method))
    (error (e)
      (format nil "Server error: ~A" e))))

(defun serve-static-file (uri-path)
  "Serve static files from *static-dir*. Returns T if file was served, NIL otherwise."
  (when (and *static-dir* (probe-file *static-dir*))
    (let* ((clean-path (if (string= uri-path "/") "/index.html" uri-path))
           (file-path (merge-pathnames (subseq clean-path 1) *static-dir*)))

      ;; Security: prevent directory traversal
      (when (and (probe-file file-path)
                 (not (pathname-match-p file-path "**/..**")))
        (setf (hunchentoot:content-type*) (get-mime-type file-path))
        (setf (hunchentoot:return-code*) hunchentoot:+http-ok+)
        (hunchentoot:handle-static-file file-path)
        (return-from serve-static-file t))))

  ;; If not found and not an API request, serve index.html for SPA routing
  (when (and *static-dir*
             (not (search "/api" uri-path))
             (not (search "/health" uri-path)))
    (let ((index-path (merge-pathnames "index.html" *static-dir*)))
      (when (probe-file index-path)
        (setf (hunchentoot:content-type*) "text/html")
        (setf (hunchentoot:return-code*) hunchentoot:+http-ok+)
        (hunchentoot:handle-static-file index-path)
        (return-from serve-static-file t))))

  nil)

(defun get-mime-type (file-path)
  "Get MIME type based on file extension"
  (let ((ext (pathname-type file-path)))
    (cond
      ((string= ext "html") "text/html")
      ((string= ext "css") "text/css")
      ((string= ext "js") "application/javascript")
      ((string= ext "json") "application/json")
      ((string= ext "png") "image/png")
      ((string= ext "jpg") "image/jpeg")
      ((string= ext "jpeg") "image/jpeg")
      ((string= ext "gif") "image/gif")
      ((string= ext "svg") "image/svg+xml")
      ((string= ext "ico") "image/x-icon")
      ((string= ext "woff") "font/woff")
      ((string= ext "woff2") "font/woff2")
      ((string= ext "ttf") "font/ttf")
      ((string= ext "eot") "application/vnd.ms-fontobject")
      (t "application/octet-stream"))))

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

(defun start-http-server (&key (port *default-port*) (database-path "hemis.db") (static-dir nil))
  "Start the HTTP server"
  (when *acceptor*
    (format t "Server already running on port ~A~%" (hunchentoot:acceptor-port *acceptor*))
    (return-from start-http-server *acceptor*))

  ;; Set static directory if provided
  (when static-dir
    (setf *static-dir* (probe-file static-dir)))

  (format t "Initializing database at ~A...~%" database-path)
  (hemis-v2.notes:init-database database-path)

  (format t "Starting HTTP server on port ~A...~%" port)
  (setf *acceptor* (make-instance 'hemis-acceptor :port port))
  (hunchentoot:start *acceptor*)

  (format t "~%Hemis v2 API Server~%")
  (format t "===================~%")
  (format t "Port: ~A~%" port)
  (format t "Database: ~A~%" database-path)
  (when *static-dir*
    (format t "Static files: ~A~%" *static-dir*))
  (format t "~%Endpoints:~%")
  (format t "  POST /api       - JSON-RPC API~%")
  (format t "  GET  /health    - Health check~%")
  (when *static-dir*
    (format t "  GET  /          - Frontend UI~%"))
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

(defun restart-http-server (&key (port *default-port*) (database-path "hemis.db") (static-dir nil))
  "Restart the HTTP server"
  (stop-http-server)
  (sleep 1)
  (start-http-server :port port :database-path database-path :static-dir static-dir))
