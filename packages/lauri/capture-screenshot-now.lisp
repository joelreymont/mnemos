(ql:quickload '(:bordeaux-threads :usocket) :silent t)
(load "src/swank-client.lisp")

(defun do-capture ()
  (let ((conn (hemis-swank-client:swank-connect "localhost" 4008)))
    (if conn
        (progn
          (format t "Connected! Capturing screenshot...~%")
          (let ((result (hemis-swank-client:swank-eval
                         conn
                         "(lauri:capture-app-window \"/Users/joel/Work/hemis/packages/lauri/screenshots/updated-styling.png\")"
                         :package "LAURI")))
            (format t "Result: ~A~%" result))
          (hemis-swank-client:swank-disconnect conn)
          (format t "Done~%"))
        (format t "Failed to connect~%"))))

(do-capture)
