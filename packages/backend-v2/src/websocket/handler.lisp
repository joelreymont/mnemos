;;;; WebSocket Message Handler
;;;;
;;;; Handles WebSocket message routing and processing

(defpackage #:hemis-v2/websocket/handler
  (:use #:cl)
  (:import-from #:hemis-v2/websocket
                #:*connected-clients*
                #:*subscriptions*)
  (:export #:handle-message
           #:handle-subscribe
           #:handle-unsubscribe
           #:send-to-client
           #:send-to-topic))

(in-package #:hemis-v2/websocket/handler)

;;; Message handling

(defun handle-message (client-id message-string)
  "Handle incoming WebSocket message from client"
  (handler-case
      (let ((message (jonathan:parse message-string :as :alist)))
        (let ((type (cdr (assoc :type message)))
              (data (cdr (assoc :data message))))

          (cond
            ((string= type "subscribe")
             (handle-subscribe client-id data))

            ((string= type "unsubscribe")
             (handle-unsubscribe client-id data))

            ((string= type "ping")
             (send-to-client client-id (make-pong-message)))

            ((string= type "rpc")
             (handle-rpc-message client-id data))

            (t
             (format t "~&Unknown message type: ~A~%" type)
             nil))))
    (error (e)
      (format t "~&Error handling message: ~A~%" e)
      (send-error-to-client client-id (format nil "~A" e)))))

(defun handle-subscribe (client-id data)
  "Subscribe client to a topic"
  (let ((topic (cdr (assoc :topic data))))
    (when topic
      (pushnew client-id (gethash topic hemis-v2/websocket:*subscriptions*)
               :test #'string=)
      (send-to-client client-id
                     (jonathan:to-json
                      (list :type "subscribed"
                            :topic topic)))
      (format t "~&Client ~A subscribed to topic: ~A~%" client-id topic))))

(defun handle-unsubscribe (client-id data)
  "Unsubscribe client from a topic"
  (let ((topic (cdr (assoc :topic data))))
    (when topic
      (setf (gethash topic hemis-v2/websocket:*subscriptions*)
            (remove client-id
                   (gethash topic hemis-v2/websocket:*subscriptions*)
                   :test #'string=))
      (send-to-client client-id
                     (jonathan:to-json
                      (list :type "unsubscribed"
                            :topic topic)))
      (format t "~&Client ~A unsubscribed from topic: ~A~%" client-id topic))))

(defun handle-rpc-message (client-id data)
  "Handle JSON-RPC request over WebSocket"
  (let* ((method (cdr (assoc :method data)))
         (params (cdr (assoc :params data)))
         (id (cdr (assoc :id data))))

    ;; Forward to RPC handler
    (let ((result (hemis-v2/rpc:handle-rpc-request
                   (jonathan:to-json
                    (list :jsonrpc "2.0"
                          :method method
                          :params params
                          :id id)))))

      ;; Send result back to client
      (send-to-client client-id result))))

;;; Sending messages

(defun send-to-client (client-id message)
  "Send message to a specific client"
  (let ((connection (gethash client-id hemis-v2/websocket:*connected-clients*)))
    (when connection
      (handler-case
          (hunchensocket:send-text-message connection message)
        (error (e)
          (format t "~&Error sending to client ~A: ~A~%" client-id e)
          ;; Remove dead connection
          (remhash client-id hemis-v2/websocket:*connected-clients*))))))

(defun send-to-topic (topic message)
  "Send message to all subscribers of a topic"
  (let ((subscribers (gethash topic hemis-v2/websocket:*subscriptions*)))
    (dolist (client-id subscribers)
      (send-to-client client-id message))))

(defun send-error-to-client (client-id error-message)
  "Send error message to client"
  (send-to-client client-id
                 (jonathan:to-json
                  (list :type "error"
                        :message error-message
                        :timestamp (get-universal-time)))))

;;; Message constructors

(defun make-pong-message ()
  "Create pong response message"
  (jonathan:to-json
   (list :type "pong"
         :timestamp (get-universal-time))))

(defun make-event-message (event-type data &optional topic)
  "Create event message"
  (jonathan:to-json
   (list :type "event"
         :event event-type
         :data data
         :topic topic
         :timestamp (get-universal-time))))

;;; Cleanup

(defun cleanup-client (client-id)
  "Clean up client subscriptions and connections"
  ;; Remove from all topic subscriptions
  (maphash (lambda (topic subscribers)
             (setf (gethash topic hemis-v2/websocket:*subscriptions*)
                   (remove client-id subscribers :test #'string=)))
           hemis-v2/websocket:*subscriptions*)

  ;; Remove connection
  (remhash client-id hemis-v2/websocket:*connected-clients*)

  (format t "~&Client ~A cleaned up~%" client-id))
