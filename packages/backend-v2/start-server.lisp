#!/usr/bin/env sbcl --script

;;; Start Hemis v2 HTTP Server

(require :asdf)
(load "~/quicklisp/setup.lisp")

(format t "Loading Hemis v2...~%")
(ql:quickload '(:hemis-v2) :silent t)

(defun main ()
  (let ((port (or (parse-integer (or (uiop:getenv "HEMIS_PORT") "7777")
                                :junk-allowed t)
                  7777))
        (db-path (or (uiop:getenv "HEMIS_DB") "hemis.db"))
        (static-dir (uiop:getenv "HEMIS_STATIC")))

    (hemis-v2.api:start-http-server :port port
                                    :database-path db-path
                                    :static-dir static-dir)

    (format t "Press Ctrl+C to stop the server~%~%")

    (handler-case
        (loop (sleep 1))
      (#+sbcl sb-sys:interactive-interrupt
       #+ccl ccl:interrupt-signal-condition
       #+clisp system::simple-interrupt-condition
       #+ecl ext:interactive-interrupt
       #+allegro excl:interrupt-signal
       ()
       (format t "~%Shutting down...~%")
       (hemis-v2.api:stop-http-server)
       (format t "Goodbye!~%")
       (uiop:quit 0)))))

(main)
