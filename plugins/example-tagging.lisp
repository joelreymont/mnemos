;;;; Example plugin: Auto-Tagging
;;;;
;;;; Demonstrates AI-like functionality by auto-suggesting tags based on content

(in-package #:hemis-v2/plugins)

(defvar *tag-keywords* (make-hash-table :test 'equal)
  "Mapping of keywords to suggested tags")

;; Initialize keyword mappings
(setf (gethash "bug" *tag-keywords*) '("bug" "issue" "fix-needed"))
(setf (gethash "feature" *tag-keywords*) '("feature" "enhancement" "new"))
(setf (gethash "todo" *tag-keywords*) '("todo" "task" "pending"))
(setf (gethash "refactor" *tag-keywords*) '("refactor" "cleanup" "improvement"))
(setf (gethash "documentation" *tag-keywords*) '("docs" "documentation"))
(setf (gethash "test" *tag-keywords*) '("test" "testing" "qa"))
(setf (gethash "security" *tag-keywords*) '("security" "vulnerability" "critical"))
(setf (gethash "performance" *tag-keywords*) '("performance" "optimization" "speed"))

(defun extract-keywords (text)
  "Extract potential keywords from text"
  (let ((words (cl-ppcre:split "\\s+" (string-downcase text)))
        (keywords '()))
    (dolist (word words)
      (when (gethash word *tag-keywords*)
        (pushnew word keywords :test #'equal)))
    keywords))

(defun suggest-tags (content title)
  "Suggest tags based on content and title"
  (let ((all-text (format nil "~A ~A" title content))
        (suggested '()))
    ;; Extract keywords
    (dolist (keyword (extract-keywords all-text))
      (dolist (tag (gethash keyword *tag-keywords*))
        (pushnew tag suggested :test #'equal)))
    ;; Limit to top 5 suggestions
    (subseq suggested 0 (min 5 (length suggested)))))

(define-plugin example-tagging
  :version "1.0.0"
  :author "Hemis Team"
  :description "Auto-suggests tags based on note content"

  ;; Hooks for tag suggestion
  :hooks ((:after-note-create .
           (on-hook :after-note-create (note-id note-data)
             (when (get-plugin-config 'example-tagging :auto-suggest)
               (let* ((title (getf note-data :title))
                      (content (getf note-data :content))
                      (suggestions (suggest-tags content title)))
                 (when suggestions
                   (plugin-info-log "Suggested tags for note ~A: ~{~A~^, ~}"
                                  note-id suggestions)
                   ;; Save suggestions
                   (let ((all-suggestions (load-plugin-data 'example-tagging 'suggestions '())))
                     (push (list :note-id note-id
                               :tags suggestions
                               :timestamp (get-universal-time))
                           all-suggestions)
                     (save-plugin-data 'example-tagging 'suggestions all-suggestions)))))))

          (:tag-created .
           (on-hook :tag-created (tag-name)
             (plugin-info-log "New tag created: ~A" tag-name)
             ;; Track tag usage
             (let ((usage (load-plugin-data 'example-tagging 'tag-usage '())))
               (incf (getf usage (intern tag-name) 0))
               (save-plugin-data 'example-tagging 'tag-usage usage)))))

  ;; Commands for tag management
  :commands (("tags:suggest" .
              (define-command tags-suggest (note-id)
                "Manually suggest tags for a note"
                (plugin-info-log "Suggesting tags for note ~A" note-id)
                ;; This would fetch note and suggest tags
                ;; For now, return example
                '("example" "suggested" "tags")))

             ("tags:popular" .
              (define-command tags-popular ()
                "Show most popular tags"
                (let ((usage (load-plugin-data 'example-tagging 'tag-usage '())))
                  (if usage
                      (let ((sorted (sort (loop for tag in usage by #'cddr
                                              for count in (cdr usage) by #'cddr
                                              collect (cons tag count))
                                        #'>
                                        :key #'cdr)))
                        (plugin-info-log "Popular tags:")
                        (loop for (tag . count) in (subseq sorted 0 (min 10 (length sorted)))
                              do (plugin-info-log "  ~A: ~A uses" tag count))
                        sorted)
                      (plugin-info-log "No tag usage data yet")))))

             ("tags:add-keyword" .
              (define-command tags-add-keyword (keyword tags)
                "Add a keyword-to-tags mapping"
                (setf (gethash keyword *tag-keywords*) tags)
                (plugin-info-log "Added keyword mapping: ~A -> ~{~A~^, ~}"
                               keyword tags)
                t)))

  ;; Configuration
  :config (:auto-suggest t
           :min-confidence 0.5
           :max-suggestions 5)

  ;; Initialization
  :init (lambda ()
          (plugin-info-log "Auto-tagging plugin initialized")
          (plugin-info-log "Auto-suggest is ~A"
                         (if (get-plugin-config 'example-tagging :auto-suggest)
                             "enabled"
                             "disabled")))

  ;; Cleanup
  :cleanup (lambda ()
             (plugin-info-log "Auto-tagging plugin cleanup complete")))
