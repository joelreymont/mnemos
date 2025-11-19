;;;; WebSocket Server Implementation
;;;;
;;;; Full WebSocket server using Hunchensocket

(defpackage #:hemis-v2/websocket/impl
  (:use #:cl)
  (:import-from #:hemis-v2/websocket
                #:*websocket-server*
                #:*websocket-port*
                #:*connected-clients*
                #:*subscriptions*)
  (:import-from #:hemis-v2/websocket/handler
                #:handle-message
                #:cleanup-client)
  (:export #:start-websocket-server-impl
           #:stop-websocket-server-impl))

(in-package #:hemis-v2/websocket/impl)

;;; Hunchensocket setup
;;; Note: This requires hunchensocket to be loaded

#+hunchensocket
(progn
  (defclass hemis-websocket-resource (hunchensocket:websocket-resource)
    ()
    (:default-initargs :client-class 'hemis-websocket-client))

  (defclass hemis-websocket-client (hunchensocket:websocket-client)
    ((client-id :accessor client-id :initform nil)
     (connected-at :accessor connected-at :initform (get-universal-time))))

  (defvar *websocket-resource*
    (make-instance 'hemis-websocket-resource))

  ;;; WebSocket event handlers

  (defmethod hunchensocket:client-connected ((resource hemis-websocket-resource)
                                            (client hemis-websocket-client))
    "Handle new WebSocket connection"
    (let ((id (format nil "~A" (uuid:make-v4-uuid))))
      (setf (client-id client) id)
      (setf (gethash id hemis-v2/websocket:*connected-clients*) client)
      (format t "~&[WS] Client connected: ~A~%" id)

      ;; Send welcome message
      (hunchensocket:send-text-message
       client
       (jonathan:to-json
        (list :type "connected"
              :client-id id
              :server-version "2.0.0"
              :timestamp (get-universal-time))))))

  (defmethod hunchensocket:client-disconnected ((resource hemis-websocket-resource)
                                               (client hemis-websocket-client))
    "Handle WebSocket disconnection"
    (let ((id (client-id client)))
      (format t "~&[WS] Client disconnected: ~A~%" id)
      (cleanup-client id)))

  (defmethod hunchensocket:text-message-received ((resource hemis-websocket-resource)
                                                 (client hemis-websocket-client)
                                                 message)
    "Handle incoming text message"
    (let ((id (client-id client)))
      (format t "~&[WS] Message from ~A: ~A~%" id message)
      (handle-message id message)))

  ;;; Server control

  (defun start-websocket-server-impl (&optional (port *websocket-port*))
    "Start WebSocket server using Hunchensocket"
    (when hemis-v2/websocket:*websocket-server*
      (warn "WebSocket server already running")
      (return-from start-websocket-server-impl nil))

    (format t "~&Starting WebSocket server on port ~A...~%" port)

    ;; Create Hunchentoot acceptor with WebSocket support
    (let ((acceptor (make-instance 'hunchensocket:websocket-acceptor
                                  :port port
                                  :access-log-destination nil
                                  :message-log-destination nil)))

      ;; Register WebSocket resource
      (pushnew (hunchensocket:make-websocket-client-initargs acceptor *websocket-resource*)
              (hunchentoot:acceptor-dispatch-table acceptor)
              :test #'equal)

      ;; Start acceptor
      (hunchentoot:start acceptor)

      (setf hemis-v2/websocket:*websocket-server* acceptor)

      (format t "~&[WS] WebSocket server started on ws://localhost:~A~%" port)
      t))

  (defun stop-websocket-server-impl ()
    "Stop WebSocket server"
    (when hemis-v2/websocket:*websocket-server*
      (format t "~&Stopping WebSocket server...~%")

      ;; Disconnect all clients
      (maphash (lambda (id client)
                (declare (ignore id))
                (handler-case
                    (hunchensocket:close-connection client)
                  (error (e)
                    (format t "~&Error closing connection: ~A~%" e))))
              hemis-v2/websocket:*connected-clients*)

      ;; Clear state
      (clrhash hemis-v2/websocket:*connected-clients*)
      (clrhash hemis-v2/websocket:*subscriptions*)

      ;; Stop acceptor
      (hunchentoot:stop hemis-v2/websocket:*websocket-server*)

      (setf hemis-v2/websocket:*websocket-server* nil)

      (format t "~&[WS] WebSocket server stopped~%")
      t)))

;;; Fallback implementation without Hunchensocket

#-hunchensocket
(progn
  (defun start-websocket-server-impl (&optional (port *websocket-port*))
    "Placeholder when Hunchensocket is not available"
    (format t "~&[WS] Hunchensocket not available~%")
    (format t "~&[WS] Install with: (ql:quickload :hunchensocket)~%")
    (format t "~&[WS] WebSocket functionality will be limited~%")
    nil)

  (defun stop-websocket-server-impl ()
    "Placeholder when Hunchensocket is not available"
    (format t "~&[WS] WebSocket server not running~%")
    nil))
