;;;; WebSocket Server for Hemis v2
;;;;
;;;; Real-time bidirectional communication using WebSocket
;;;;
;;;; Future implementation will use Hunchentoot WebSocket support or websocket-driver

(defpackage #:hemis-v2/websocket
  (:use #:cl)
  (:export #:start-websocket-server
           #:stop-websocket-server
           #:broadcast-event
           #:subscribe-to-topic))

(in-package #:hemis-v2/websocket)

;;; WebSocket server state

(defvar *websocket-server* nil
  "WebSocket server instance")

(defvar *websocket-port* 7778
  "WebSocket server port")

(defvar *connected-clients* (make-hash-table :test 'equal)
  "Connected WebSocket clients")

(defvar *subscriptions* (make-hash-table :test 'equal)
  "Topic subscriptions: topic -> list of client-ids")

;;; Server control

(defun start-websocket-server (&optional (port *websocket-port*))
  "Start WebSocket server"
  ;; Try to load implementation
  (handler-case
      (progn
        (require 'hemis-v2/websocket/impl)
        (funcall (find-symbol "START-WEBSOCKET-SERVER-IMPL"
                             :hemis-v2/websocket/impl)
                port))
    (error (e)
      (format t "~&Failed to start WebSocket server: ~A~%" e)
      (format t "~&Make sure hunchensocket is installed: (ql:quickload :hunchensocket)~%")
      nil)))

(defun stop-websocket-server ()
  "Stop WebSocket server"
  (handler-case
      (funcall (find-symbol "STOP-WEBSOCKET-SERVER-IMPL"
                           :hemis-v2/websocket/impl))
    (error (e)
      (format t "~&Failed to stop WebSocket server: ~A~%" e)
      nil)))

;;; Event broadcasting

(defun broadcast-event (event-type data &optional topic)
  "Broadcast event to all connected clients or specific topic subscribers"
  (let ((message (jonathan:to-json
                  (list :type event-type
                        :data data
                        :timestamp (get-universal-time)))))
    (if topic
        ;; Broadcast to topic subscribers
        (let ((subscribers (gethash topic *subscriptions*)))
          (format t "~&Broadcasting to topic ~A (~D subscribers)~%" topic (length subscribers))
          ;; Would send to each subscriber
          )
        ;; Broadcast to all
        (format t "~&Broadcasting to all clients: ~A~%" message))
    message))

(defun subscribe-to-topic (client-id topic)
  "Subscribe client to a topic"
  (push client-id (gethash topic *subscriptions*))
  (format t "~&Client ~A subscribed to ~A~%" client-id topic))

;;; Integration with plugin system

(defun notify-note-update (note-id)
  "Notify clients of note update"
  (broadcast-event :note-updated (list :note-id note-id) :notes))

(defun notify-tag-created (tag-name)
  "Notify clients of new tag"
  (broadcast-event :tag-created (list :tag tag-name) :tags))
