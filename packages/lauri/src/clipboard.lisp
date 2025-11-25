;;;; clipboard.lisp
;;;; Clipboard support for Lauri applications
;;;; Provides NSPasteboard bindings for system clipboard access

(in-package :lauri)

;;; NSPasteboard constants
(defparameter +ns-pasteboard-type-string+ "public.utf8-plain-text"
  "UTI for plain text on the clipboard")

;;; NSPasteboard bindings
(defun ns-pasteboard-general ()
  "Get the general pasteboard (system clipboard)"
  (@ (objc-class "NSPasteboard") :|generalPasteboard|))

(defun ns-pasteboard-clear-contents (pasteboard)
  "Clear the contents of the pasteboard"
  (objc-msg-send-0 pasteboard (objc-sel "clearContents") :long))

(defun ns-pasteboard-set-string (pasteboard string type)
  "Set a string on the pasteboard with the given type"
  (let ((nsstring (lisp-string-to-nsstring string))
        (nstype (lisp-string-to-nsstring type)))
    (objc-msg-send-2 pasteboard (objc-sel "setString:forType:")
                     id nsstring
                     id nstype
                     :int)))

(defun ns-pasteboard-string-for-type (pasteboard type)
  "Get a string from the pasteboard for the given type"
  (let* ((nstype (lisp-string-to-nsstring type))
         (nsstring (objc-msg-send-1 pasteboard (objc-sel "stringForType:")
                                    id nstype id)))
    (unless (cffi:null-pointer-p nsstring)
      (nsstring-to-lisp-string nsstring))))

(defun ns-pasteboard-types (pasteboard)
  "Get the types available on the pasteboard"
  (@ pasteboard :types))

;;; High-level API

(defun clipboard-read ()
  "Read text from the system clipboard
   Returns: String or nil if clipboard is empty or doesn't contain text"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((pasteboard (ns-pasteboard-general)))
      (ns-pasteboard-string-for-type pasteboard +ns-pasteboard-type-string+))))

(defun clipboard-write (text)
  "Write text to the system clipboard
   Returns: t on success, nil on failure"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((pasteboard (ns-pasteboard-general)))
      ;; Clear first
      (ns-pasteboard-clear-contents pasteboard)
      ;; Write the string
      (let ((result (ns-pasteboard-set-string pasteboard text +ns-pasteboard-type-string+)))
        (not (zerop result))))))

(defun clipboard-has-text-p ()
  "Check if the clipboard contains text
   Returns: t if clipboard has text, nil otherwise"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let* ((pasteboard (ns-pasteboard-general))
           (text (ns-pasteboard-string-for-type pasteboard +ns-pasteboard-type-string+)))
      (and text (not (string= text ""))))))

(defun clipboard-clear ()
  "Clear the clipboard contents"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((pasteboard (ns-pasteboard-general)))
      (ns-pasteboard-clear-contents pasteboard))))
