#!/usr/bin/env sbcl --script
;;; build-binary.lisp - Build standalone SBCL binary for Hemis v2

(load "~/quicklisp/setup.lisp")

;; Add current directory to ASDF registry
(push #P"./" asdf:*central-registry*)

;; Load the system
(format t "~%Loading Hemis v2 system...~%")
(ql:quickload :hemis-v2 :silent t)

;; Create the binary
(format t "~%Building binary...~%")

(defun main ()
  "Main entry point for the Hemis application."
  (format t "~%")
  (format t "╔════════════════════════════════════════╗~%")
  (format t "║    Hemis v2 - Second Brain for Code   ║~%")
  (format t "╔════════════════════════════════════════╗~%")
  (format t "~%")

  ;; Parse command line arguments
  (let* ((args (uiop:command-line-arguments))
         (port (or (parse-integer (or (uiop:getenv "HEMIS_PORT") "7777")
                                  :junk-allowed t)
                   7777))
         (db-path (or (uiop:getenv "HEMIS_DB")
                     (merge-pathnames "hemis.db" (uiop:getcwd))))
         (static-dir (or (uiop:getenv "HEMIS_STATIC")
                        (merge-pathnames "Resources/static/"
                                       (uiop:pathname-directory-pathname
                                        (uiop:pathname-directory-pathname
                                         (uiop:argv0)))))))

    ;; Check for help flag
    (when (member "--help" args :test #'string=)
      (format t "Usage: hemis [OPTIONS]~%~%")
      (format t "Options:~%")
      (format t "  --help              Show this help message~%")
      (format t "  --version           Show version information~%")
      (format t "~%Environment Variables:~%")
      (format t "  HEMIS_PORT          Server port (default: 7777)~%")
      (format t "  HEMIS_DB            Database file path (default: hemis.db)~%")
      (format t "  HEMIS_STATIC        Static files directory~%")
      (format t "~%")
      (uiop:quit 0))

    ;; Check for version flag
    (when (member "--version" args :test #'string=)
      (format t "Hemis v2.0.0~%")
      (format t "Backend: Common Lisp (SBCL ~A)~%" (lisp-implementation-version))
      (format t "Frontend: React + TypeScript~%")
      (uiop:quit 0))

    ;; Initialize database
    (format t "Initializing database: ~A~%" db-path)
    (hemis-v2.notes:init-database (namestring db-path))

    ;; Start HTTP server
    (format t "Starting server on port ~A...~%" port)
    (format t "Static files: ~A~%" static-dir)
    (hemis-v2.api:start-http-server :port port :static-dir (namestring static-dir))

    (format t "~%")
    (format t "✓ Server started successfully!~%")
    (format t "~%")
    (format t "Open http://localhost:~A in your browser~%" port)
    (format t "~%")
    (format t "Press Ctrl+C to stop the server~%")
    (format t "~%")

    ;; Keep the process running
    (handler-case
        (loop (sleep 1))
      (#+sbcl sb-sys:interactive-interrupt
       #+ccl ccl:interrupt-signal-condition
       #+clisp system::simple-interrupt-condition
       #+ecl ext:interactive-interrupt
       #+allegro excl:interrupt-signal
       ()
       (format t "~%~%Shutting down...~%")
       (hemis-v2.api:stop-http-server)
       (format t "✓ Server stopped~%")
       (uiop:quit 0)))))

;; Save the binary
(save-lisp-and-die "hemis"
                   :toplevel #'main
                   :executable t
                   :compression t
                   #+sb-core-compression :compression
                   #+sb-core-compression t)
