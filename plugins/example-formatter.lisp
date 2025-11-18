;;;; Example plugin: Formatter
;;;;
;;;; Demonstrates content transformation by auto-formatting note content

(in-package #:hemis-v2/plugins)

(defun format-markdown (content)
  "Basic markdown formatting improvements"
  ;; Add blank lines before headers
  (let ((formatted (cl-ppcre:regex-replace-all
                    "([^\\n])\\n(#+\\s)"
                    content
                    "\\1\\n\\n\\2")))
    ;; Add blank lines before lists
    (setf formatted (cl-ppcre:regex-replace-all
                     "([^\\n])\\n([*-]\\s)"
                     formatted
                     "\\1\\n\\n\\2"))
    ;; Fix code block formatting
    (setf formatted (cl-ppcre:regex-replace-all
                     "```([^\\n])"
                     formatted
                     "```\\n\\1"))
    formatted))

(defun add-timestamp (content)
  "Add last-modified timestamp to content"
  (format nil "~A~%~%---~%*Last modified: ~A*"
          content
          (local-time:format-timestring
           nil
           (local-time:now)
           :format '(:year "-" (:month 2) "-" (:day 2) " "
                     (:hour 2) ":" (:min 2)))))

(define-plugin example-formatter
  :version "1.0.0"
  :author "Hemis Team"
  :description "Auto-formats note content with markdown improvements"

  ;; Hooks for content transformation
  :hooks ((:note-render .
           (on-hook :note-render (content)
             (when (get-plugin-config 'example-formatter :enabled)
               (let ((formatted content))
                 ;; Apply markdown formatting
                 (when (get-plugin-config 'example-formatter :format-markdown)
                   (setf formatted (format-markdown formatted)))
                 ;; Add timestamp
                 (when (get-plugin-config 'example-formatter :add-timestamp)
                   (setf formatted (add-timestamp formatted)))
                 formatted))))

          (:before-note-create .
           (on-hook :before-note-create (note-data)
             (when (get-plugin-config 'example-formatter :format-on-create)
               (let ((content (getf note-data :content)))
                 (when content
                   (setf (getf note-data :content)
                         (format-markdown content)))))))

          (:before-note-update .
           (on-hook :before-note-update (note-id updates)
             (declare (ignore note-id))
             (when (get-plugin-config 'example-formatter :format-on-update)
               (let ((content (getf updates :content)))
                 (when content
                   (setf (getf updates :content)
                         (format-markdown content))))))))

  ;; Commands for format control
  :commands (("format:enable" .
              (define-command format-enable ()
                "Enable auto-formatting"
                (set-plugin-config 'example-formatter :enabled t)
                (plugin-info-log "Auto-formatting enabled")
                t))

             ("format:disable" .
              (define-command format-disable ()
                "Disable auto-formatting"
                (set-plugin-config 'example-formatter :enabled nil)
                (plugin-info-log "Auto-formatting disabled")
                t))

             ("format:status" .
              (define-command format-status ()
                "Show formatter status"
                (let ((config (plugin-config (get-plugin 'example-formatter))))
                  (plugin-info-log "Formatter Status:")
                  (plugin-info-log "  Enabled: ~A" (getf config :enabled))
                  (plugin-info-log "  Format markdown: ~A" (getf config :format-markdown))
                  (plugin-info-log "  Add timestamp: ~A" (getf config :add-timestamp))
                  (plugin-info-log "  Format on create: ~A" (getf config :format-on-create))
                  (plugin-info-log "  Format on update: ~A" (getf config :format-on-update))
                  config))))

  ;; Configuration
  :config (:enabled t
           :format-markdown t
           :add-timestamp nil
           :format-on-create t
           :format-on-update t)

  ;; Initialization
  :init (lambda ()
          (plugin-info-log "Formatter plugin initialized")
          (plugin-info-log "Auto-formatting is ~A"
                         (if (get-plugin-config 'example-formatter :enabled)
                             "enabled"
                             "disabled")))

  ;; Cleanup
  :cleanup (lambda ()
             (plugin-info-log "Formatter plugin cleanup complete")))
