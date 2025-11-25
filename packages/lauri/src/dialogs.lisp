;;;; dialogs.lisp
;;;; File dialog support for Lauri applications
;;;; Provides NSOpenPanel and NSSavePanel bindings for native macOS file dialogs

(in-package :lauri)

;;; NSSavePanel (base class for file panels)
(defun ns-save-panel ()
  "Create a new NSSavePanel"
  (@ (objc-class "NSSavePanel") :|savePanel|))

(defun ns-save-panel-set-title (panel title)
  "Set the panel title"
  (@ panel "setTitle:" (lisp-string-to-nsstring title)))

(defun ns-save-panel-set-message (panel message)
  "Set the panel message"
  (@ panel "setMessage:" (lisp-string-to-nsstring message)))

(defun ns-save-panel-set-prompt (panel prompt)
  "Set the button prompt (e.g., 'Save' or 'Open')"
  (@ panel "setPrompt:" (lisp-string-to-nsstring prompt)))

(defun ns-save-panel-set-name-field-string-value (panel value)
  "Set the default filename in the save panel"
  (@ panel "setNameFieldStringValue:" (lisp-string-to-nsstring value)))

(defun ns-save-panel-set-directory-url (panel url)
  "Set the initial directory"
  (@ panel "setDirectoryURL:" url))

(defun ns-save-panel-set-can-create-directories (panel value)
  "Allow or disallow creating directories"
  (objc-msg-send-1 panel (objc-sel "setCanCreateDirectories:") :int (if value 1 0) :void))

(defun ns-save-panel-set-shows-hidden-files (panel value)
  "Show or hide hidden files"
  (objc-msg-send-1 panel (objc-sel "setShowsHiddenFiles:") :int (if value 1 0) :void))

(defun ns-save-panel-set-allowed-content-types (panel types)
  "Set allowed file types using UTType (macOS 11+)
   types should be a list of UTType objects"
  (@ panel "setAllowedContentTypes:" types))

(defun ns-save-panel-run-modal (panel)
  "Run the panel modally and return result (1 = OK, 0 = Cancel)"
  (objc-msg-send-0 panel (objc-sel "runModal") :long))

(defun ns-save-panel-url (panel)
  "Get the selected URL"
  (@ panel :URL))

;;; NSOpenPanel (subclass of NSSavePanel)
(defun ns-open-panel ()
  "Create a new NSOpenPanel"
  (@ (objc-class "NSOpenPanel") :|openPanel|))

(defun ns-open-panel-set-can-choose-files (panel value)
  "Allow or disallow choosing files"
  (objc-msg-send-1 panel (objc-sel "setCanChooseFiles:") :int (if value 1 0) :void))

(defun ns-open-panel-set-can-choose-directories (panel value)
  "Allow or disallow choosing directories"
  (objc-msg-send-1 panel (objc-sel "setCanChooseDirectories:") :int (if value 1 0) :void))

(defun ns-open-panel-set-allows-multiple-selection (panel value)
  "Allow or disallow multiple file selection"
  (objc-msg-send-1 panel (objc-sel "setAllowsMultipleSelection:") :int (if value 1 0) :void))

(defun ns-open-panel-set-resolves-aliases (panel value)
  "Resolve aliases to their targets"
  (objc-msg-send-1 panel (objc-sel "setResolvesAliases:") :int (if value 1 0) :void))

(defun ns-open-panel-urls (panel)
  "Get all selected URLs (for multiple selection)"
  (@ panel :URLs))

;;; UTType helpers for file type filtering
(defun ut-type-for-identifier (identifier)
  "Get UTType for a uniform type identifier (e.g., 'public.image', 'public.plain-text')"
  (@ (objc-class "UTType") "typeWithIdentifier:" (lisp-string-to-nsstring identifier)))

(defun ut-type-for-extension (extension)
  "Get UTType for a file extension (e.g., 'txt', 'png')"
  (@ (objc-class "UTType") "typeWithFilenameExtension:" (lisp-string-to-nsstring extension)))

(defun create-ut-type-array (types)
  "Create an NSArray of UTTypes from a list of file extensions or UTI strings"
  (let ((array (@ (objc-class "NSMutableArray") :alloc)))
    (@ array :init)
    (dolist (type types)
      (let ((ut-type (cond
                       ;; If it starts with "public." treat as UTI
                       ((and (stringp type) (search "public." type))
                        (ut-type-for-identifier type))
                       ;; Otherwise treat as file extension
                       (t (ut-type-for-extension type)))))
        (unless (cffi:null-pointer-p ut-type)
          (@ array "addObject:" ut-type))))
    array))

;;; NSURL to string conversion
(defun nsurl-to-string (url)
  "Convert NSURL to Lisp string (file path)"
  (unless (cffi:null-pointer-p url)
    (let ((path (@ url :path)))
      (unless (cffi:null-pointer-p path)
        (nsstring-to-lisp-string path)))))

(defun nsarray-urls-to-list (array)
  "Convert NSArray of NSURLs to list of path strings"
  (let ((count (objc-msg-send-0 array (objc-sel "count") :unsigned-long))
        (result nil))
    (dotimes (i count)
      (let ((url (objc-msg-send-1 array (objc-sel "objectAtIndex:") :unsigned-long i id)))
        (let ((path (nsurl-to-string url)))
          (when path
            (push path result)))))
    (nreverse result)))

;;; High-level API

(defun open-file-dialog (&key title message prompt
                              (directory nil)
                              (multiple nil)
                              (choose-directories nil)
                              (choose-files t)
                              (show-hidden nil)
                              (types nil))
  "Open a file selection dialog
   Returns: Single path string if multiple is nil, list of paths if multiple is t
            Returns nil if user cancels

   Arguments:
   :title - Dialog window title
   :message - Message shown in dialog
   :prompt - Button label (default 'Open')
   :directory - Initial directory (path string)
   :multiple - Allow multiple file selection
   :choose-directories - Allow selecting directories
   :choose-files - Allow selecting files (default t)
   :show-hidden - Show hidden files
   :types - List of allowed file types (extensions like \"txt\" or UTIs like \"public.image\")"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((panel (ns-open-panel)))
      ;; Configure panel
      (when title
        (ns-save-panel-set-title panel title))
      (when message
        (ns-save-panel-set-message panel message))
      (when prompt
        (ns-save-panel-set-prompt panel prompt))
      (when directory
        (let ((dir-url (ns-url-file-url-with-path directory)))
          (ns-save-panel-set-directory-url panel dir-url)))

      ;; Open panel specific options
      (ns-open-panel-set-can-choose-files panel choose-files)
      (ns-open-panel-set-can-choose-directories panel choose-directories)
      (ns-open-panel-set-allows-multiple-selection panel multiple)
      (ns-save-panel-set-shows-hidden-files panel show-hidden)

      ;; Set allowed types if specified
      (when types
        (let ((type-array (create-ut-type-array types)))
          (ns-save-panel-set-allowed-content-types panel type-array)))

      ;; Run the panel
      (let ((result (ns-save-panel-run-modal panel)))
        (if (= result 1)  ; NSModalResponseOK = 1
            (if multiple
                (nsarray-urls-to-list (ns-open-panel-urls panel))
                (nsurl-to-string (ns-save-panel-url panel)))
            nil)))))

(defun save-file-dialog (&key title message prompt
                              (default-name nil)
                              (directory nil)
                              (show-hidden nil)
                              (can-create-directories t)
                              (types nil))
  "Open a save file dialog
   Returns: Path string where to save, or nil if user cancels

   Arguments:
   :title - Dialog window title
   :message - Message shown in dialog
   :prompt - Button label (default 'Save')
   :default-name - Default filename
   :directory - Initial directory (path string)
   :show-hidden - Show hidden files
   :can-create-directories - Allow creating new directories (default t)
   :types - List of allowed file types (extensions like \"txt\" or UTIs like \"public.image\")"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((panel (ns-save-panel)))
      ;; Configure panel
      (when title
        (ns-save-panel-set-title panel title))
      (when message
        (ns-save-panel-set-message panel message))
      (when prompt
        (ns-save-panel-set-prompt panel prompt))
      (when default-name
        (ns-save-panel-set-name-field-string-value panel default-name))
      (when directory
        (let ((dir-url (ns-url-file-url-with-path directory)))
          (ns-save-panel-set-directory-url panel dir-url)))

      ;; Save panel options
      (ns-save-panel-set-shows-hidden-files panel show-hidden)
      (ns-save-panel-set-can-create-directories panel can-create-directories)

      ;; Set allowed types if specified
      (when types
        (let ((type-array (create-ut-type-array types)))
          (ns-save-panel-set-allowed-content-types panel type-array)))

      ;; Run the panel
      (let ((result (ns-save-panel-run-modal panel)))
        (if (= result 1)  ; NSModalResponseOK = 1
            (nsurl-to-string (ns-save-panel-url panel))
            nil)))))

(defun choose-directory-dialog (&key title message prompt
                                     (directory nil)
                                     (multiple nil)
                                     (show-hidden nil)
                                     (can-create-directories t))
  "Open a directory selection dialog
   Returns: Single path string if multiple is nil, list of paths if multiple is t
            Returns nil if user cancels

   Arguments:
   :title - Dialog window title
   :message - Message shown in dialog
   :prompt - Button label (default 'Choose')
   :directory - Initial directory (path string)
   :multiple - Allow multiple directory selection
   :show-hidden - Show hidden files
   :can-create-directories - Allow creating new directories (default t)"
  (open-file-dialog :title title
                    :message message
                    :prompt (or prompt "Choose")
                    :directory directory
                    :multiple multiple
                    :choose-directories t
                    :choose-files nil
                    :show-hidden show-hidden))
