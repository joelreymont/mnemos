;;;; test-swank-client.lisp
;;;; Test the Hemis Swank client

(ql:quickload '(:bordeaux-threads :usocket) :silent t)

(load "/Users/joel/Work/hemis/packages/lauri/src/swank-client.lisp")

(defun test-swank-connection ()
  "Test connecting to running Hemis app and capturing screenshot"
  (format t "~&Connecting to Swank on localhost:4008...~%")
  (let ((conn (hemis-swank-client:swank-connect "localhost" 4008)))
    (if conn
        (progn
          (format t "Connected!~%")
          (unwind-protect
               (progn
                 ;; Simple test
                 (format t "~&Testing evaluation...~%")
                 (multiple-value-bind (result success error)
                     (hemis-swank-client:swank-eval conn "(+ 1 2)")
                   (format t "Result: ~S, Success: ~S, Error: ~S~%"
                           result success error))

                 ;; Test screenshot capture
                 (format t "~&Testing screenshot capture...~%")
                 (multiple-value-bind (result success error)
                     (hemis-swank-client:swank-eval
                      conn
                      "(lauri:capture-app-window \"/Users/joel/Work/hemis/screenshots/swank-test.png\")"
                      :package "LAURI")
                   (format t "Screenshot result: ~S~%Success: ~S~%Error: ~S~%"
                           result success error)))
            (hemis-swank-client:swank-disconnect conn)))
        (format t "Failed to connect!~%"))))

(test-swank-connection)
