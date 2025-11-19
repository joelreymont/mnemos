;;;; Export/Import Plugin
;;;;
;;;; Export notes to various formats and import from external sources

(in-package #:hemis-v2/plugins)

;;; Configuration

(defparameter *export-dir* "exports/"
  "Default export directory")

(defparameter *supported-formats* '("markdown" "org" "html" "json")
  "Supported export formats")

;;; Export functions

(defun export-note-to-markdown (note-id output-file)
  "Export a single note to markdown file"
  (let ((note (hemis-v2/notes:get-note-by-id note-id)))
    (when note
      (ensure-directories-exist (directory-namestring output-file))

      (with-open-file (out output-file
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
        ;; Write frontmatter
        (format out "---~%")
        (format out "id: ~A~%" (gethash "id" note))
        (format out "title: ~A~%" (gethash "title" note))
        (format out "tags: [~{~A~^, ~}]~%" (gethash "tags" note))
        (format out "created: ~A~%" (gethash "created_at" note))
        (format out "updated: ~A~%" (gethash "updated_at" note))
        (format out "---~%~%")

        ;; Write content
        (format out "# ~A~%~%" (gethash "title" note))
        (format out "~A~%" (gethash "content" note))

        ;; Write metadata
        (format out "~%~%---~%")
        (format out "*Tags: ~{`~A`~^, ~}*~%" (gethash "tags" note))))))

(defun export-all-notes-to-markdown (dir)
  "Export all notes to markdown files"
  (let ((notes (hemis-v2/notes:list-notes))
        (count 0))

    (ensure-directories-exist dir)

    (dolist (note notes)
      (let* ((id (gethash "id" note))
             (title (gethash "title" note))
             ;; Sanitize filename
             (filename (cl-ppcre:regex-replace-all
                       "[^a-zA-Z0-9-]"
                       (string-downcase title)
                       "-"))
             (output-file (format nil "~A~A-~A.md" dir filename id)))

        (export-note-to-markdown id output-file)
        (incf count)))

    (format nil "Exported ~D notes to ~A" count dir)))

(defun export-to-org-mode (note-id output-file)
  "Export note to Emacs Org mode format"
  (let ((note (hemis-v2/notes:get-note-by-id note-id)))
    (when note
      (with-open-file (out output-file
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
        ;; Org header
        (format out "#+TITLE: ~A~%" (gethash "title" note))
        (format out "#+TAGS: ~{~A~^ ~}~%" (gethash "tags" note))
        (format out "#+DATE: ~A~%~%" (gethash "created_at" note))

        ;; Content (convert markdown to org)
        (format out "~A~%" (markdown-to-org (gethash "content" note)))))))

(defun markdown-to-org (markdown)
  "Simple markdown to org-mode conversion"
  (let ((text markdown))
    ;; Convert headers
    (setf text (cl-ppcre:regex-replace-all "^### (.*)" text "*** \\1"))
    (setf text (cl-ppcre:regex-replace-all "^## (.*)" text "** \\1"))
    (setf text (cl-ppcre:regex-replace-all "^# (.*)" text "* \\1"))

    ;; Convert code blocks
    (setf text (cl-ppcre:regex-replace-all "```([^`]+)```" text
                                          "#+BEGIN_SRC \\1#+END_SRC"))

    ;; Convert inline code
    (setf text (cl-ppcre:regex-replace-all "`([^`]+)`" text "=\\1="))

    text))

(defun export-to-json (note-ids output-file)
  "Export notes to JSON format"
  (let ((notes (mapcar #'hemis-v2/notes:get-note-by-id note-ids)))
    (with-open-file (out output-file
                        :direction :output
                        :if-exists :supersede
                        :if-does-not-exist :create)
      (format out "~A" (jonathan:to-json notes :from :alist)))))

;;; Import functions

(defun import-from-markdown (markdown-file)
  "Import note from markdown file"
  (with-open-file (in markdown-file)
    (let ((in-frontmatter nil)
          (frontmatter '())
          (content ""))

      ;; Parse file
      (loop for line = (read-line in nil)
            while line
            do (cond
                 ;; Start of frontmatter
                 ((string= line "---")
                  (setf in-frontmatter (not in-frontmatter)))

                 ;; Parse frontmatter
                 (in-frontmatter
                  (let ((parts (cl-ppcre:split ":\\s*" line :limit 2)))
                    (when (= (length parts) 2)
                      (push (cons (first parts) (second parts))
                            frontmatter))))

                 ;; Accumulate content
                 (t
                  (setf content (concatenate 'string content line (string #\Newline))))))

      ;; Create note
      (let ((title (or (cdr (assoc "title" frontmatter :test #'string=))
                      "Imported Note"))
            (tags-str (cdr (assoc "tags" frontmatter :test #'string=)))
            (tags (when tags-str
                   (cl-ppcre:split ",\\s*" tags-str))))

        (hemis-v2/notes:create-note
         :title title
         :content (string-trim '(#\Space #\Newline) content)
         :tags tags)))))

(defun import-directory (dir)
  "Import all markdown files from directory"
  (let ((files (directory (merge-pathnames "*.md" dir)))
        (count 0))

    (dolist (file files)
      (handler-case
          (progn
            (import-from-markdown file)
            (incf count))
        (error (e)
          (format t "~&Failed to import ~A: ~A~%" file e))))

    (format nil "Imported ~D notes from ~A" count dir)))

;;; Commands

(defun cmd-export (args)
  "Export command handler"
  (let ((format (or (getf args :format) "markdown"))
        (output (or (getf args :output) *export-dir*))
        (note-id (getf args :id)))

    (cond
      ((string= format "markdown")
       (if note-id
           (export-note-to-markdown note-id
                                   (format nil "~Anote-~A.md" output note-id))
           (export-all-notes-to-markdown output)))

      ((string= format "org")
       (when note-id
         (export-to-org-mode note-id
                            (format nil "~Anote-~A.org" output note-id))))

      ((string= format "json")
       (export-to-json (if note-id
                          (list note-id)
                          (mapcar (lambda (n) (gethash "id" n))
                                 (hemis-v2/notes:list-notes)))
                      (format nil "~Aexport.json" output)))

      (t
       (format nil "Unsupported format: ~A. Use: ~{~A~^, ~}"
               format *supported-formats*)))))

(defun cmd-import (args)
  "Import command handler"
  (let ((source (getf args :source)))

    (cond
      ((not source)
       "Error: Source file or directory required")

      ((probe-file source)
       (if (directory-pathname-p source)
           (import-directory source)
           (import-from-markdown source)))

      (t
       (format nil "Error: Source not found: ~A" source)))))

;;; Plugin definition

(define-plugin export-import
  :version "1.0.0"
  :author "Hemis Team"
  :description "Export notes to various formats and import from external sources"

  :config
  (let ((config (make-hash-table :test 'equal)))
    (setf (gethash "export-dir" config) *export-dir*)
    (setf (gethash "auto-export" config) nil)
    config)

  :commands
  `(("export" . ,#'cmd-export)
    ("import" . ,#'cmd-import))

  :init
  (lambda (plugin)
    (format t "~&Export/Import plugin initialized~%")
    (format t "~&Supported formats: ~{~A~^, ~}~%" *supported-formats*))

  :cleanup
  (lambda (plugin)
    (format t "~&Export/Import plugin cleanup complete~%")))
