;;;; capture-screenshot.lisp
;;;; Reload UI and capture screenshot

(ql:quickload '(:bordeaux-threads :usocket) :silent t)
(load "/Users/joel/Work/hemis/packages/lauri/src/swank-client.lisp")

(defun reload-and-capture ()
  "Reload the UI and capture screenshot"
  (format t "~&Connecting to Swank...~%")
  (let ((conn (hemis-swank-client:swank-connect "localhost" 4008)))
    (if conn
        (progn
          (format t "Connected!~%")
          (unwind-protect
               (progn
                 ;; Reload the webview
                 (format t "~&Reloading UI...~%")
                 (multiple-value-bind (result success error)
                     (hemis-swank-client:swank-eval
                      conn
                      "(progn (lauri::reload-webview (lauri::get-main-window)) :reloaded)")
                   (format t "Reload: ~A~%" (if success result error)))

                 ;; Wait for UI to render
                 (sleep 3)

                 ;; Capture screenshot
                 (format t "~&Capturing screenshot...~%")
                 (multiple-value-bind (result success error)
                     (hemis-swank-client:swank-eval
                      conn
                      "(lauri:capture-app-window \"/Users/joel/Work/hemis/screenshots/vscode-styled.png\")"
                      :package "LAURI")
                   (format t "Screenshot: ~A~%" (if success result error))))
            (hemis-swank-client:swank-disconnect conn)))
        (format t "Failed to connect!~%"))))

(reload-and-capture)
