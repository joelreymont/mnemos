;;;; context.lisp
;;;; Context management for command execution

(in-package :hemis.router)

;;; ----------------------------------------------------------------------------
;;; Command Context Structure
;;; ----------------------------------------------------------------------------

(defstruct (command-context (:constructor %make-context))
  "Context for command execution."
  (project-path nil :type (or null string))   ; Current project path
  (current-file nil :type (or null string))   ; Current file being viewed
  (current-symbol nil :type (or null string)) ; Current symbol focus
  (conversation-id nil :type (or null string)) ; Conversation ID for LLM
  (workspace (make-hash-table :test 'equal) :type hash-table) ; Arbitrary KV store
  (history '() :type list))                    ; Command history

(defun make-context (&key project-path current-file current-symbol conversation-id)
  "Create a new command context."
  (%make-context :project-path project-path
                 :current-file current-file
                 :current-symbol current-symbol
                 :conversation-id conversation-id))

;;; ----------------------------------------------------------------------------
;;; Context Operations
;;; ----------------------------------------------------------------------------

(defun update-context (context key value)
  "Update a context value.
   KEY can be :project-path, :current-file, :current-symbol, etc.
   For arbitrary values, stores in workspace hash table."
  (case key
    (:project-path
     (setf (command-context-project-path context) value))
    (:current-file
     (setf (command-context-current-file context) value))
    (:current-symbol
     (setf (command-context-current-symbol context) value))
    (:conversation-id
     (setf (command-context-conversation-id context) value))
    (otherwise
     (setf (gethash key (command-context-workspace context)) value)))
  context)

(defun get-context-value (context key &optional default)
  "Get a value from context."
  (case key
    (:project-path
     (command-context-project-path context))
    (:current-file
     (command-context-current-file context))
    (:current-symbol
     (command-context-current-symbol context))
    (:conversation-id
     (command-context-conversation-id context))
    (otherwise
     (gethash key (command-context-workspace context) default))))

(defun clear-context (context &key keep-project)
  "Clear context state.
   If KEEP-PROJECT is T, preserves project-path."
  (unless keep-project
    (setf (command-context-project-path context) nil))
  (setf (command-context-current-file context) nil)
  (setf (command-context-current-symbol context) nil)
  (setf (command-context-conversation-id context) nil)
  (setf (command-context-workspace context) (make-hash-table :test 'equal))
  (setf (command-context-history context) '())
  context)

;;; ----------------------------------------------------------------------------
;;; History Management
;;; ----------------------------------------------------------------------------

(defun add-to-history (context command result)
  "Add a command and its result to history."
  (push (list :command command
              :result result
              :timestamp (get-universal-time))
        (command-context-history context))
  ;; Keep only last 50 items
  (when (> (length (command-context-history context)) 50)
    (setf (command-context-history context)
          (subseq (command-context-history context) 0 50)))
  context)

(defun get-recent-history (context &optional (n 10))
  "Get the N most recent commands from history."
  (subseq (command-context-history context) 0
          (min n (length (command-context-history context)))))

;;; ----------------------------------------------------------------------------
;;; LLM Context Assembly
;;; ----------------------------------------------------------------------------

(defun gather-llm-context (context &key (max-tokens 2000))
  "Gather relevant context for an LLM query.
   Returns a string with assembled context."
  (with-output-to-string (stream)
    ;; Project information
    (when (command-context-project-path context)
      (format stream "Project: ~A~%~%" (command-context-project-path context)))

    ;; Current file
    (when (command-context-current-file context)
      (format stream "Current file: ~A~%~%" (command-context-current-file context))
      ;; TODO: Include file content snippet
      )

    ;; Current symbol
    (when (command-context-current-symbol context)
      (format stream "Current symbol: ~A~%~%" (command-context-current-symbol context))
      ;; TODO: Include symbol definition
      )

    ;; Recent history
    (let ((recent (get-recent-history context 5)))
      (when recent
        (format stream "Recent commands:~%")
        (dolist (item recent)
          (format stream "  - ~A~%" (getf item :command)))
        (format stream "~%")))

    ;; TODO: Estimate tokens and truncate if needed
    ))

(defun gather-code-context (context target)
  "Gather code context for a specific target (file, symbol, etc.).
   Returns relevant code snippets."
  ;; Placeholder implementation
  (format nil ";; Code context for ~A in project ~A~%;; (To be implemented with hemis.index integration)"
          target
          (or (command-context-project-path context) "unknown")))

(defun gather-symbol-context (context symbol-name)
  "Gather context for a specific symbol.
   Returns definition, documentation, and usage sites."
  ;; Placeholder implementation
  (format nil ";; Symbol context for ~A~%;; (To be implemented with hemis.index integration)"
          symbol-name))

;;; ----------------------------------------------------------------------------
;;; Context-Aware Parameter Resolution
;;; ----------------------------------------------------------------------------

(defun resolve-relative-path (context path)
  "Resolve a relative path based on current context.
   If path is absolute, returns as-is.
   If relative, resolves relative to project-path or current-file."
  (cond
    ;; Absolute path
    ((and (> (length path) 0)
          (char= (char path 0) #\/))
     path)

    ;; Relative to current file
    ((command-context-current-file context)
     (merge-pathnames path (command-context-current-file context)))

    ;; Relative to project
    ((command-context-project-path context)
     (merge-pathnames path (command-context-project-path context)))

    ;; No context, return as-is
    (t path)))

(defun resolve-symbol (context symbol-name)
  "Resolve a symbol name, considering current context.
   Handles qualified vs unqualified symbols."
  ;; Simple implementation - just return the symbol name
  ;; In a real system, would check current package, imports, etc.
  symbol-name)

;;; ----------------------------------------------------------------------------
;;; Context Serialization
;;; ----------------------------------------------------------------------------

(defun context-to-plist (context)
  "Convert context to a plist for serialization."
  (list :project-path (command-context-project-path context)
        :current-file (command-context-current-file context)
        :current-symbol (command-context-current-symbol context)
        :conversation-id (command-context-conversation-id context)
        :workspace (hash-table-to-alist (command-context-workspace context))
        :history (command-context-history context)))

(defun context-from-plist (plist)
  "Restore context from a plist."
  (let ((context (make-context
                  :project-path (getf plist :project-path)
                  :current-file (getf plist :current-file)
                  :current-symbol (getf plist :current-symbol)
                  :conversation-id (getf plist :conversation-id))))
    ;; Restore workspace
    (dolist (pair (getf plist :workspace))
      (setf (gethash (car pair) (command-context-workspace context))
            (cdr pair)))
    ;; Restore history
    (setf (command-context-history context) (getf plist :history))
    context))

(defun hash-table-to-alist (hash-table)
  "Convert hash table to alist."
  (loop for key being the hash-keys of hash-table
        using (hash-value value)
        collect (cons key value)))

;;; ----------------------------------------------------------------------------
;;; Context Helpers
;;; ----------------------------------------------------------------------------

(defun context-has-project-p (context)
  "Check if context has a project loaded."
  (not (null (command-context-project-path context))))

(defun context-summary (context)
  "Get a human-readable summary of the context."
  (with-output-to-string (stream)
    (format stream "Context Summary:~%")
    (format stream "  Project: ~A~%"
            (or (command-context-project-path context) "none"))
    (format stream "  Current file: ~A~%"
            (or (command-context-current-file context) "none"))
    (format stream "  Current symbol: ~A~%"
            (or (command-context-current-symbol context) "none"))
    (format stream "  Conversation: ~A~%"
            (or (command-context-conversation-id context) "none"))
    (format stream "  History items: ~A~%"
            (length (command-context-history context)))))
