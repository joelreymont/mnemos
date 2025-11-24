;;;; build-binary.lisp
;;;; Build a standalone SBCL executable for Hemis backend

(load "~/quicklisp/setup.lisp")
(asdf:load-asd (merge-pathnames "hemis.asd" *load-truename*))
(asdf:load-asd (merge-pathnames "../mcp/mcp.asd" *load-truename*))
(ql:quickload :hemis :silent t)
(ql:quickload :mcp :silent t)

(defun main ()
  "Main entry point for standalone Hemis backend."
  (format t "~%Starting Hemis backend server...~%")
  (format t "Version: 0.1.0~%")
  (format t "~%")

  ;; Get configuration from environment or use defaults
  (let ((port (parse-integer (or (uiop:getenv "HEMIS_SERVER_PORT") "7777")))
        (host (or (uiop:getenv "HEMIS_SERVER_HOST") "127.0.0.1")))

    (format t "Server will start on http://~A:~D~%" host port)
    (format t "Logs: ~~/.hemis/logs/hemis.log~%")
    (format t "Database: ~~/.hemis/notes.db~%")
    (format t "~%")

    ;; Start the server
    (hemis.server:start-server :port port :host host)

    (format t "~%Server started successfully!~%")
    (format t "Press Ctrl+C to stop.~%~%")

    ;; Keep the process alive
    (loop (sleep 1))))

;; Build the binary
(format t "~%Building standalone Hemis executable...~%")

(sb-ext:save-lisp-and-die "hemis-backend"
                          :toplevel #'main
                          :executable t
                          :compression t
                          :save-runtime-options t)
