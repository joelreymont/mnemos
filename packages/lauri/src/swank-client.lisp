;;;; swank-client.lisp
;;;; Minimal Swank client for Hemis
;;;;
;;;; A simple client that can connect to a running Swank server and evaluate code.
;;;; Handles unknown packages gracefully by creating stub packages on the fly.

(defpackage :hemis-swank-client
  (:use :cl)
  (:local-nicknames (:bt :bordeaux-threads))
  (:export #:swank-connect
           #:swank-disconnect
           #:swank-eval
           #:swank-eval-async
           #:with-swank-connection
           #:swank-connection
           #:swank-connection-p
           #:connection-host
           #:connection-port
           #:connection-alive-p))

(in-package :hemis-swank-client)

;;; Connection structure
(defstruct swank-connection
  "A connection to a Swank server"
  (host "localhost" :type string)
  (port 4005 :type integer)
  (socket nil)
  (stream nil)
  (alive-p t :type boolean)
  (request-counter 0 :type integer)
  (lock (bt:make-lock "swank-connection-lock")))

;;; Package handling for reading Swank messages
;;; Key fix: pre-create common stub packages and handle unknown ones

(defvar *stub-packages* (make-hash-table :test 'equal)
  "Cache of stub packages created for unknown package references")

;; Pre-create common stub packages that Swank might reference
(eval-when (:load-toplevel :execute)
  (dolist (pkg-name '("CFFI-FEATURES" "CFFI-SYS" "CFFI" "SWANK" "SWANK-IO-PACKAGE"
                      "SWANK-BACKEND" "SWANK-MOP" "SWANK-LOADER" "SWANK-GRAY"
                      "SWANK-MATCH" "SWANK-RPC" "SB-BSD-SOCKETS" "SB-SYS"
                      "SB-INTROSPECT" "SB-DEBUG" "SB-C" "SB-PCL" "SB-MOP"))
    (unless (find-package pkg-name)
      (let ((pkg (make-package pkg-name :use '())))
        (setf (gethash pkg-name *stub-packages*) pkg)))))

(defun get-or-create-stub-package (name)
  "Get or create a stub package for reading unknown symbols"
  (or (gethash name *stub-packages*)
      (let ((pkg (or (find-package name)
                     (make-package name :use '()))))
        (setf (gethash name *stub-packages*) pkg)
        pkg)))

(defvar *swank-readtable*
  (let ((rt (copy-readtable nil)))
    rt)
  "Readtable used for reading Swank messages")

;;; Reader that handles unknown packages
(defun read-swank-message (string)
  "Read a Swank message, handling unknown packages gracefully.
   Loops until successful, creating stub packages as needed."
  (let ((*readtable* *swank-readtable*)
        (*read-eval* nil))  ; Prevent #. evaluation for safety
    (loop for attempt from 1 to 10  ; Max attempts to prevent infinite loop
          do (handler-case
                 (return (read-from-string string))
               (package-error (c)
                 ;; Extract package name and create stub package
                 (let ((pkg-name (package-error-package c)))
                   (when pkg-name
                     (get-or-create-stub-package
                      (if (stringp pkg-name) pkg-name (princ-to-string pkg-name))))))
               (error (c)
                 ;; On other errors, give up and return nil
                 (format *error-output* "~&Read error: ~A~%" c)
                 (return nil))))))

;;; Low-level Swank protocol (binary with UTF-8)

(defun string-to-utf8 (string)
  "Convert string to UTF-8 octets"
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun utf8-to-string (octets)
  "Convert UTF-8 octets to string"
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defun encode-message-length (n)
  "Encode message length as 6 hex digit octets"
  (string-to-utf8 (format nil "~6,'0X" n)))

(defun decode-message-length (octets)
  "Decode 6 hex digit length from octets"
  (parse-integer (utf8-to-string octets) :radix 16))

(defun send-message (connection sexp)
  "Send a Swank message"
  (let* ((stream (swank-connection-stream connection))
         (payload-str (let ((*print-case* :downcase)
                            (*package* (find-package :cl-user)))
                        (prin1-to-string sexp)))
         ;; Convert to UTF-8 and add newline
         (payload-octets (string-to-utf8 payload-str))
         ;; Length includes trailing newline
         (length (1+ (length payload-octets)))
         (length-octets (encode-message-length length)))
    (bt:with-lock-held ((swank-connection-lock connection))
      (write-sequence length-octets stream)
      (write-sequence payload-octets stream)
      (write-byte (char-code #\Newline) stream)
      (force-output stream))))

(defun receive-message (connection &key (timeout 30))
  "Receive a Swank message with timeout.
   Returns the message or NIL on timeout/error."
  (let ((socket (swank-connection-socket connection))
        (stream (swank-connection-stream connection)))
    (handler-case
        (progn
          ;; Wait for data with timeout
          (unless (usocket:wait-for-input socket :timeout timeout :ready-only t)
            (return-from receive-message nil))
          ;; Read 6-byte length header
          (let ((length-octets (make-array 6 :element-type '(unsigned-byte 8))))
            (read-sequence length-octets stream)
            (let* ((length (decode-message-length length-octets))
                   (payload-octets (make-array length :element-type '(unsigned-byte 8))))
              ;; Read message payload
              (read-sequence payload-octets stream)
              ;; Convert to string and parse
              (read-swank-message (utf8-to-string payload-octets)))))
      (error (e)
        (format *error-output* "~&Receive error: ~A~%" e)
        nil))))

;;; High-level API

(defun swank-connect (host port)
  "Connect to a Swank server. Returns a SWANK-CONNECTION or NIL on failure."
  (handler-case
      (let* ((socket (usocket:socket-connect host port :element-type '(unsigned-byte 8)))
             (stream (usocket:socket-stream socket))
             (conn (make-swank-connection
                    :host host
                    :port port
                    :socket socket
                    :stream stream)))
        ;; Swank doesn't send initial messages - it waits for client commands
        conn)
    (error (e)
      (format *error-output* "~&Failed to connect to Swank: ~A~%" e)
      nil)))

(defun swank-disconnect (connection)
  "Disconnect from a Swank server"
  (when connection
    (setf (swank-connection-alive-p connection) nil)
    (handler-case
        (usocket:socket-close (swank-connection-socket connection))
      (error () nil))))

(defun next-request-id (connection)
  "Generate a unique request ID"
  (bt:with-lock-held ((swank-connection-lock connection))
    (incf (swank-connection-request-counter connection))))

(defun swank-eval (connection form-string &key (package "COMMON-LISP-USER") (timeout 30))
  "Evaluate FORM-STRING on the remote Swank server.
   Returns (VALUES result-string success-p error-message)"
  (let* ((id (next-request-id connection))
         ;; Use swank:interactive-eval which is available in base Swank
         (interactive-eval (intern "INTERACTIVE-EVAL" (get-or-create-stub-package "SWANK")))
         (msg `(:emacs-rex (,interactive-eval ,form-string) ,package t ,id)))
    (send-message connection msg)
    ;; Wait for response
    (loop with deadline = (+ (get-internal-real-time)
                             (* timeout internal-time-units-per-second))
          for response = (receive-message connection :timeout 1)
          do (cond
               ;; Got our response
               ((and (listp response)
                     (eq (car response) :return)
                     (eql (third response) id))
                (let ((value (second response)))
                  (cond
                    ((and (listp value) (eq (car value) :ok))
                     (return (values (second value) t nil)))
                    ((and (listp value) (eq (car value) :abort))
                     (return (values nil nil (second value))))
                    (t
                     (return (values value t nil))))))
               ;; Ignore other messages (debug events, etc)
               ((null response)
                ;; Check timeout
                (when (> (get-internal-real-time) deadline)
                  (return (values nil nil "Timeout waiting for response"))))
               (t
                ;; Some other message, continue waiting
                nil)))))

(defun swank-eval-async (connection form-string callback
                         &key (package "COMMON-LISP-USER"))
  "Evaluate FORM-STRING asynchronously, calling CALLBACK with result.
   CALLBACK receives (result-string success-p error-message)"
  (bt:make-thread
   (lambda ()
     (multiple-value-bind (result success error)
         (swank-eval connection form-string :package package)
       (funcall callback result success error)))
   :name "swank-eval-async"))

(defmacro with-swank-connection ((var host port) &body body)
  "Execute BODY with VAR bound to a Swank connection.
   Ensures the connection is closed on exit."
  `(let ((,var (swank-connect ,host ,port)))
     (unless ,var
       (error "Failed to connect to Swank at ~A:~A" ,host ,port))
     (unwind-protect
          (progn ,@body)
       (swank-disconnect ,var))))
