;;;; menu.lisp
;;;; Menu system for Lauri applications
;;;; Provides NSMenu and NSMenuItem bindings for native macOS menus

(in-package :lauri)

;;; NSMenu bindings

(defun ns-menu-alloc ()
  "Allocate a new NSMenu"
  (@ (objc-class "NSMenu") :alloc))

(defun ns-menu-init (menu)
  "Initialize an NSMenu"
  (@ menu :init))

(defun ns-menu-init-with-title (menu title)
  "Initialize an NSMenu with title"
  (@ menu "initWithTitle:" (lisp-string-to-nsstring title)))

(defun ns-menu-add-item (menu item)
  "Add an NSMenuItem to menu"
  (@ menu "addItem:" item))

(defun ns-menu-add-item-with-title (menu title action key-equivalent)
  "Add item with title, action, and keyboard shortcut"
  (objc-msg-send-3 menu (objc-sel "addItemWithTitle:action:keyEquivalent:")
                   id (lisp-string-to-nsstring title)
                   sel (if action (objc-sel action) (cffi:null-pointer))
                   id (lisp-string-to-nsstring key-equivalent)
                   id))

(defun ns-menu-add-separator (menu)
  "Add a separator item to menu"
  (let ((separator (@ (objc-class "NSMenuItem") :|separatorItem|)))
    (ns-menu-add-item menu separator)))

(defun ns-menu-set-submenu (menu submenu for-item)
  "Set a submenu for an item"
  (objc-msg-send-2 menu (objc-sel "setSubmenu:forItem:")
                   id submenu id for-item :void))

;;; NSMenuItem bindings

(defun ns-menu-item-alloc ()
  "Allocate a new NSMenuItem"
  (@ (objc-class "NSMenuItem") :alloc))

(defun ns-menu-item-init (item)
  "Initialize an NSMenuItem"
  (@ item :init))

(defun ns-menu-item-init-with-title (item title action key-equivalent)
  "Initialize an NSMenuItem with title, action, and keyboard shortcut"
  (objc-msg-send-3 item (objc-sel "initWithTitle:action:keyEquivalent:")
                   id (lisp-string-to-nsstring title)
                   sel (if action (objc-sel action) (cffi:null-pointer))
                   id (lisp-string-to-nsstring key-equivalent)
                   id))

(defun ns-menu-item-set-submenu (item submenu)
  "Set the submenu for a menu item"
  (@ item "setSubmenu:" submenu))

(defun ns-menu-item-set-target (item target)
  "Set the target for a menu item action"
  (@ item "setTarget:" target))

(defun ns-menu-item-set-enabled (item enabled)
  "Enable or disable a menu item"
  (objc-msg-send-1 item (objc-sel "setEnabled:") :int (if enabled 1 0) :void))

(defun ns-menu-item-set-key-equivalent-modifier-mask (item mask)
  "Set modifier mask for key equivalent
   Common masks: Command=1048576, Shift=131072, Option=524288, Control=262144"
  (objc-msg-send-1 item (objc-sel "setKeyEquivalentModifierMask:") :unsigned-long mask :void))

;;; NSApplication menu methods

(defun ns-application-set-main-menu (app menu)
  "Set the main menu for the application"
  (@ app "setMainMenu:" menu))

(defun ns-application-main-menu (app)
  "Get the main menu of the application"
  (@ app :|mainMenu|))

;;; Standard modifier masks
(defparameter +ns-command-key-mask+ (ash 1 20))    ; 1048576
(defparameter +ns-shift-key-mask+ (ash 1 17))      ; 131072
(defparameter +ns-option-key-mask+ (ash 1 19))     ; 524288
(defparameter +ns-control-key-mask+ (ash 1 18))    ; 262144

;;; High-level menu API

(defun create-menu (title)
  "Create a new menu with the given title"
  (let ((menu (ns-menu-alloc)))
    (ns-menu-init-with-title menu title)
    menu))

(defun create-menu-item (title &key action key (modifiers +ns-command-key-mask+) target)
  "Create a menu item
   title: Display text
   action: Selector name as string (e.g. \"terminate:\")
   key: Keyboard shortcut key (e.g. \"q\" for Cmd+Q)
   modifiers: Modifier mask (default: Command)
   target: Target object for the action"
  (let* ((item (ns-menu-item-alloc))
         (key-equiv (or key "")))
    (ns-menu-item-init-with-title item title action key-equiv)
    (when (and key modifiers)
      (ns-menu-item-set-key-equivalent-modifier-mask item modifiers))
    (when target
      (ns-menu-item-set-target item target))
    item))

(defun create-separator-item ()
  "Create a separator menu item"
  (@ (objc-class "NSMenuItem") :|separatorItem|))

(defun add-submenu (parent-menu title submenu)
  "Add a submenu to a parent menu"
  (let ((item (create-menu-item title)))
    (ns-menu-item-set-submenu item submenu)
    (ns-menu-add-item parent-menu item)
    item))

;;; Standard application menu creation

(defun create-app-menu (app-name)
  "Create the application menu (leftmost menu with app name)"
  (let ((menu (create-menu app-name)))
    ;; About
    (ns-menu-add-item menu
                      (create-menu-item (format nil "About ~A" app-name)
                                       :action "orderFrontStandardAboutPanel:"))
    (ns-menu-add-item menu (create-separator-item))

    ;; Preferences (Cmd+,)
    (ns-menu-add-item menu
                      (create-menu-item "Preferences..."
                                       :action nil
                                       :key ","))
    (ns-menu-add-item menu (create-separator-item))

    ;; Services submenu
    (let ((services-menu (create-menu "Services")))
      (add-submenu menu "Services" services-menu)
      ;; Register services menu with app
      (@ (ns-application-shared-application) "setServicesMenu:" services-menu))
    (ns-menu-add-item menu (create-separator-item))

    ;; Hide/Show
    (ns-menu-add-item menu
                      (create-menu-item (format nil "Hide ~A" app-name)
                                       :action "hide:"
                                       :key "h"))
    (ns-menu-add-item menu
                      (create-menu-item "Hide Others"
                                       :action "hideOtherApplications:"
                                       :key "h"
                                       :modifiers (logior +ns-command-key-mask+ +ns-option-key-mask+)))
    (ns-menu-add-item menu
                      (create-menu-item "Show All"
                                       :action "unhideAllApplications:"))
    (ns-menu-add-item menu (create-separator-item))

    ;; Quit (Cmd+Q)
    (ns-menu-add-item menu
                      (create-menu-item (format nil "Quit ~A" app-name)
                                       :action "terminate:"
                                       :key "q"))
    menu))

(defun create-edit-menu ()
  "Create the standard Edit menu"
  (let ((menu (create-menu "Edit")))
    ;; Undo/Redo
    (ns-menu-add-item menu
                      (create-menu-item "Undo"
                                       :action "undo:"
                                       :key "z"))
    (ns-menu-add-item menu
                      (create-menu-item "Redo"
                                       :action "redo:"
                                       :key "z"
                                       :modifiers (logior +ns-command-key-mask+ +ns-shift-key-mask+)))
    (ns-menu-add-item menu (create-separator-item))

    ;; Cut/Copy/Paste
    (ns-menu-add-item menu
                      (create-menu-item "Cut"
                                       :action "cut:"
                                       :key "x"))
    (ns-menu-add-item menu
                      (create-menu-item "Copy"
                                       :action "copy:"
                                       :key "c"))
    (ns-menu-add-item menu
                      (create-menu-item "Paste"
                                       :action "paste:"
                                       :key "v"))
    (ns-menu-add-item menu
                      (create-menu-item "Paste and Match Style"
                                       :action "pasteAsPlainText:"
                                       :key "v"
                                       :modifiers (logior +ns-command-key-mask+ +ns-shift-key-mask+)))
    (ns-menu-add-item menu
                      (create-menu-item "Delete"
                                       :action "delete:"))
    (ns-menu-add-item menu
                      (create-menu-item "Select All"
                                       :action "selectAll:"
                                       :key "a"))
    menu))

(defun create-view-menu ()
  "Create the standard View menu"
  (let ((menu (create-menu "View")))
    (ns-menu-add-item menu
                      (create-menu-item "Enter Full Screen"
                                       :action "toggleFullScreen:"
                                       :key "f"
                                       :modifiers (logior +ns-command-key-mask+ +ns-control-key-mask+)))
    menu))

(defun create-window-menu ()
  "Create the standard Window menu"
  (let ((menu (create-menu "Window")))
    (ns-menu-add-item menu
                      (create-menu-item "Minimize"
                                       :action "performMiniaturize:"
                                       :key "m"))
    (ns-menu-add-item menu
                      (create-menu-item "Zoom"
                                       :action "performZoom:"))
    (ns-menu-add-item menu (create-separator-item))
    (ns-menu-add-item menu
                      (create-menu-item "Bring All to Front"
                                       :action "arrangeInFront:"))

    ;; Register as windows menu
    (@ (ns-application-shared-application) "setWindowsMenu:" menu)
    menu))

(defun create-help-menu (app-name)
  "Create the standard Help menu"
  (let ((menu (create-menu "Help")))
    (ns-menu-add-item menu
                      (create-menu-item (format nil "~A Help" app-name)
                                       :action "showHelp:"
                                       :key "?"))
    ;; Register as help menu
    (@ (ns-application-shared-application) "setHelpMenu:" menu)
    menu))

(defun create-default-menu-bar (app-name)
  "Create a complete default menu bar for an application"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((main-menu (create-menu "")))
      ;; App menu - simplified for now
      (let ((app-menu (create-menu app-name)))
        ;; Just Quit for now
        (ns-menu-add-item app-menu
                          (create-menu-item (format nil "Quit ~A" app-name)
                                           :action "terminate:"
                                           :key "q"))
        (add-submenu main-menu app-name app-menu))

      ;; Edit menu - minimal
      (let ((edit-menu (create-menu "Edit")))
        (ns-menu-add-item edit-menu
                          (create-menu-item "Cut" :action "cut:" :key "x"))
        (ns-menu-add-item edit-menu
                          (create-menu-item "Copy" :action "copy:" :key "c"))
        (ns-menu-add-item edit-menu
                          (create-menu-item "Paste" :action "paste:" :key "v"))
        (ns-menu-add-item edit-menu
                          (create-menu-item "Select All" :action "selectAll:" :key "a"))
        (add-submenu main-menu "Edit" edit-menu))

      ;; Set as main menu
      (ns-application-set-main-menu (ns-application-shared-application) main-menu)
      (format t "[Lauri] Created default menu bar for ~A~%" app-name)
      main-menu)))

;;; Custom menu items with Lisp callbacks

(defvar *menu-action-handlers* (make-hash-table :test 'equal)
  "Map of menu item identifiers to Lisp callback functions")

(defvar *menu-action-class* nil
  "Objective-C class for handling custom menu actions")

(cffi:defcallback menu-action-callback :void
    ((self id) (cmd sel) (sender id))
  "Called when a custom menu item is selected"
  (declare (ignore cmd))
  (handler-case
      (let* ((tag (objc-msg-send-0 sender (objc-sel "tag") :long))
             (handler (gethash tag *menu-action-handlers*)))
        (when handler
          (funcall handler)))
    (error (e)
      (format t "[Lauri] Error in menu action callback: ~A~%" e))))

(defun ensure-menu-action-class ()
  "Create the Objective-C class for custom menu actions"
  (unless *menu-action-class*
    (let ((superclass (objc-class "NSObject"))
          (class-name "LauriMenuActionHandler"))
      (let ((new-class (objc-allocate-class-pair superclass class-name 0)))
        (when (cffi:null-pointer-p new-class)
          (error 'lauri-error :message "Failed to allocate LauriMenuActionHandler class"))
        (unless (class-add-method new-class
                                 (objc-sel "menuAction:")
                                 (cffi:callback menu-action-callback)
                                 "v@:@")
          (error 'lauri-error :message "Failed to add menu action method"))
        (objc-register-class-pair new-class)
        (setf *menu-action-class* new-class))))
  *menu-action-class*)

(defvar *menu-action-handler-instance* nil
  "Singleton instance of menu action handler")

(defvar *next-menu-tag* 1000
  "Counter for menu item tags")

(defun get-menu-action-handler ()
  "Get or create the menu action handler instance"
  (ensure-menu-action-class)
  (unless *menu-action-handler-instance*
    (setf *menu-action-handler-instance*
          (@ (@ *menu-action-class* :alloc) :init)))
  *menu-action-handler-instance*)

(defun create-custom-menu-item (title callback &key key (modifiers +ns-command-key-mask+))
  "Create a menu item with a Lisp callback function
   title: Display text
   callback: Lisp function to call when selected
   key: Keyboard shortcut
   modifiers: Modifier mask"
  (let* ((item (ns-menu-item-alloc))
         (key-equiv (or key ""))
         (tag (incf *next-menu-tag*)))
    (ns-menu-item-init-with-title item title "menuAction:" key-equiv)
    (when (and key modifiers)
      (ns-menu-item-set-key-equivalent-modifier-mask item modifiers))
    (ns-menu-item-set-target item (get-menu-action-handler))
    ;; Set tag to identify this item
    (objc-msg-send-1 item (objc-sel "setTag:") :long tag :void)
    ;; Store callback
    (setf (gethash tag *menu-action-handlers*) callback)
    item))
