;;;; objc.lisp
;;;; Objective-C runtime bindings for calling macOS APIs from Lisp
;;;;
;;;; This provides low-level access to the Objective-C runtime,
;;;; allowing us to call NSApplication, NSWindow, WKWebView, etc.

(in-package :lauri)

;;; Load Objective-C runtime library
(cffi:define-foreign-library libobjc
  (t (:default "libobjc")))

(cffi:use-foreign-library libobjc)

;;; Objective-C types
(cffi:defctype id :pointer)
(cffi:defctype sel :pointer)
(cffi:defctype objc-class :pointer)
(cffi:defctype objc-ivar :pointer)
(cffi:defctype objc-method :pointer)

;;; Core Objective-C runtime functions
(cffi:defcfun ("objc_getClass" objc-get-class) objc-class
  (name :string))

(cffi:defcfun ("sel_registerName" sel-register-name) sel
  (name :string))

(cffi:defcfun ("class_addMethod" class-add-method) :boolean
  (cls objc-class)
  (name sel)
  (imp :pointer)
  (types :string))

;;; Helper macros for cleaner Objective-C calls
(defmacro objc-class (name)
  "Get an Objective-C class by name"
  `(objc-get-class ,name))

(defmacro objc-sel (name)
  "Create a selector from a string"
  `(sel-register-name ,name))

;;; objc_msgSend wrappers as macros (foreign-funcall needs compile-time types)
(defmacro objc-msg-send-0 (object selector return-type)
  "Send message with no arguments"
  `(cffi:foreign-funcall "objc_msgSend" id ,object sel ,selector ,return-type))

(defmacro objc-msg-send-1 (object selector arg1-type arg1 return-type)
  "Send message with one argument"
  `(cffi:foreign-funcall "objc_msgSend" id ,object sel ,selector ,arg1-type ,arg1 ,return-type))

(defmacro objc-msg-send-2 (object selector arg1-type arg1 arg2-type arg2 return-type)
  "Send message with two arguments"
  `(cffi:foreign-funcall "objc_msgSend" id ,object sel ,selector ,arg1-type ,arg1 ,arg2-type ,arg2 ,return-type))

(defmacro objc-msg-send-3 (object selector arg1-type arg1 arg2-type arg2 arg3-type arg3 return-type)
  "Send message with three arguments"
  `(cffi:foreign-funcall "objc_msgSend" id ,object sel ,selector ,arg1-type ,arg1 ,arg2-type ,arg2 ,arg3-type ,arg3 ,return-type))

(defmacro objc-msg-send-4 (object selector arg1-type arg1 arg2-type arg2 arg3-type arg3 arg4-type arg4 return-type)
  "Send message with four arguments"
  `(cffi:foreign-funcall "objc_msgSend" id ,object sel ,selector ,arg1-type ,arg1 ,arg2-type ,arg2 ,arg3-type ,arg3 ,arg4-type ,arg4 ,return-type))

;;; Convenience wrapper that auto-determines arity
(defmacro @ (object selector &rest args)
  "Convenient syntax for Objective-C message sends
   Examples:
   (@ window :close)                          ; no args, returns id
   (@ window :setTitle: title)                ; one id arg, returns id
   (@ window :setTitle: :pointer title id)    ; one arg with explicit types
   (@ class :method: :int 42 :float 3.14 id)  ; two args with explicit types"
  (let ((sel-name (if (keywordp selector)
                      (let ((name (symbol-name selector)))
                        ;; Check if name has mixed case (contains both upper and lowercase)
                        ;; If it does, it was created with |...| syntax - preserve it
                        (if (and (find-if #'upper-case-p name)
                                 (find-if #'lower-case-p name))
                            name  ; Mixed case - preserve as-is
                            (string-downcase name)))  ; All caps - downcase as usual
                      selector)))
    (cond
      ;; No arguments - return id
      ((null args)
       `(objc-msg-send-0 ,object (objc-sel ,sel-name) id))
      ;; One arg: assume id type for arg and return
      ((= (length args) 1)
       `(objc-msg-send-1 ,object (objc-sel ,sel-name) id ,(first args) id))
      ;; Two args: explicit type and return type
      ((= (length args) 2)
       `(objc-msg-send-1 ,object (objc-sel ,sel-name) ,@args))
      ;; Three args: type, value, return-type
      ((= (length args) 3)
       `(objc-msg-send-1 ,object (objc-sel ,sel-name) ,@args))
      ;; Four args: two explicit type pairs
      ((= (length args) 4)
       `(objc-msg-send-2 ,object (objc-sel ,sel-name) ,@args))
      ;; Five args: type1, val1, type2, val2, return
      ((= (length args) 5)
       `(objc-msg-send-2 ,object (objc-sel ,sel-name) ,@args))
      ;; Six args: three explicit type pairs
      ((= (length args) 6)
       `(objc-msg-send-3 ,object (objc-sel ,sel-name) ,@args))
      ;; Eight args: four explicit type pairs
      ((= (length args) 8)
       `(objc-msg-send-4 ,object (objc-sel ,sel-name) ,@args))
      (t
       (error "Unsupported number of arguments to @: ~A (should be 0-8)" (length args))))))

;;; Autorelease pool management
(defvar *autorelease-pool* nil)

(defmacro with-autorelease-pool (&body body)
  "Execute body within an autorelease pool"
  `(let ((*autorelease-pool* (@ (objc-class "NSAutoreleasePool") :alloc)))
     (@ *autorelease-pool* :init)
     (unwind-protect
          (progn ,@body)
       (@ *autorelease-pool* :release))))

;;; Common conversions
(defun lisp-string-to-nsstring (string)
  "Convert a Lisp string to NSString.
   Uses alloc/initWithUTF8String: for a retained string."
  (cffi:with-foreign-string (c-string string)
    (let ((nsstring (@ (objc-class "NSString") :alloc)))
      (@ nsstring "initWithUTF8String:" :pointer c-string id))))

(defun nsstring-to-lisp-string (nsstring)
  "Convert NSString to Lisp string"
  (let ((utf8-ptr (objc-msg-send-0 nsstring (objc-sel "UTF8String") :pointer)))
    (unless (cffi:null-pointer-p utf8-ptr)
      (cffi:foreign-string-to-lisp utf8-ptr))))

(defun lisp-bool-to-objc (value)
  "Convert Lisp boolean to Objective-C BOOL"
  (if value 1 0))

;;; NSLog function (C function, not Objective-C method)
(cffi:defcfun ("NSLog" %ns-log) :void
  (format :pointer)
  &rest)

(defun objc-log (format-string &rest args)
  "Log to NSLog (appears in Console.app)"
  (let ((message (apply #'format nil format-string args)))
    (%ns-log (lisp-string-to-nsstring message))))
