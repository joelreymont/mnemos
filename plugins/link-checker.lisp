;;;; Link Checker Plugin
;;;;
;;;; Validates URLs and internal links in notes

(in-package #:hemis-v2/plugins)

;;; Link extraction

(defparameter *url-regex*
  "https?://[^\\s<>\"{}|\\\\^`\\[\\]]+[^\\s<>\"{}|\\\\^`\\[\\].,:;!?]"
  "Regex pattern for matching URLs")

(defparameter *internal-link-regex*
  "\\[\\[([^\\]]+)\\]\\]"
  "Regex pattern for internal wiki-style links")

(defun extract-urls (content)
  "Extract all URLs from content"
  (cl-ppcre:all-matches-as-strings *url-regex* content))

(defun extract-internal-links (content)
  "Extract internal [[link]] references"
  (let ((links '()))
    (cl-ppcre:do-register-groups (link)
        (*internal-link-regex* content)
      (push link links))
    (nreverse links)))

;;; URL validation

(defun check-url (url)
  "Check if URL is accessible"
  (handler-case
      (let ((response (drakma:http-request url
                                          :method :head
                                          :connection-timeout 5
                                          :read-timeout 5)))
        (declare (ignore response))
        (list :url url :status "ok" :accessible t))
    (error (e)
      (list :url url
            :status "error"
            :accessible nil
            :error (format nil "~A" e)))))

(defun check-internal-link (link-text)
  "Check if internal link references an existing note"
  (let ((notes (hemis-v2/notes:search-notes link-text)))
    (if notes
        (list :link link-text
              :status "ok"
              :found t
              :matches (length notes))
        (list :link link-text
              :status "broken"
              :found nil))))

;;; Note validation

(defun validate-note-links (note-id)
  "Validate all links in a note"
  (let* ((note (hemis-v2/notes:get-note-by-id note-id))
         (content (gethash "content" note))
         (urls (extract-urls content))
         (internal-links (extract-internal-links content))
         (results (make-hash-table :test 'equal)))

    ;; Check URLs
    (setf (gethash "urls" results)
          (mapcar #'check-url urls))

    ;; Check internal links
    (setf (gethash "internal-links" results)
          (mapcar #'check-internal-link internal-links))

    ;; Summary
    (let ((total-urls (length urls))
          (broken-urls (count-if-not (lambda (r) (getf r :accessible))
                                     (gethash "urls" results)))
          (total-internal (length internal-links))
          (broken-internal (count-if-not (lambda (r) (getf r :found))
                                        (gethash "internal-links" results))))

      (setf (gethash "summary" results)
            (list :total-urls total-urls
                  :broken-urls broken-urls
                  :total-internal total-internal
                  :broken-internal broken-internal
                  :healthy (and (= broken-urls 0)
                              (= broken-internal 0)))))

    results))

(defun validate-all-notes ()
  "Validate links in all notes"
  (let ((notes (hemis-v2/notes:list-notes))
        (results '())
        (total-broken 0))

    (dolist (note notes)
      (let* ((note-id (gethash "id" note))
             (validation (validate-note-links note-id))
             (summary (gethash "summary" validation)))

        (unless (getf summary :healthy)
          (push (list :note-id note-id
                     :title (gethash "title" note)
                     :validation validation)
                results)
          (incf total-broken (+ (getf summary :broken-urls)
                               (getf summary :broken-internal))))))

    (list :total-notes (length notes)
          :notes-with-issues (length results)
          :total-broken-links total-broken
          :details results)))

;;; Auto-check hook

(defun auto-check-on-save (note)
  "Automatically check links when note is saved"
  (let* ((config (plugin-config (get-plugin 'link-checker)))
         (auto-check (gethash "auto-check" config)))

    (when auto-check
      (let* ((note-id (gethash "id" note))
             (results (validate-note-links note-id))
             (summary (gethash "summary" results)))

        (unless (getf summary :healthy)
          (format t "~&[LINK-CHECKER] Warning: Note ~A has broken links~%"
                  note-id)
          (format t "~&  Broken URLs: ~A~%" (getf summary :broken-urls))
          (format t "~&  Broken internal links: ~A~%"
                  (getf summary :broken-internal))))))

  note)

;;; Commands

(defun cmd-check-links (args)
  "Check links command handler"
  (let ((note-id (getf args :id)))

    (if note-id
        ;; Check single note
        (let ((results (validate-note-links note-id)))
          (jonathan:to-json results))

        ;; Check all notes
        (let ((results (validate-all-notes)))
          (jonathan:to-json results)))))

(defun cmd-find-broken (args)
  "Find all broken links across all notes"
  (declare (ignore args))
  (let ((results (validate-all-notes)))
    (format nil "Found ~A notes with broken links (~A total broken links)"
            (getf results :notes-with-issues)
            (getf results :total-broken-links))))

;;; Plugin definition

(define-plugin link-checker
  :version "1.0.0"
  :author "Hemis Team"
  :description "Validates URLs and internal links in notes"

  :config
  (let ((config (make-hash-table :test 'equal)))
    (setf (gethash "auto-check" config) t)
    (setf (gethash "timeout" config) 5)
    config)

  :hooks
  `((:after-note-create . ,#'auto-check-on-save)
    (:after-note-update . ,#'auto-check-on-save))

  :commands
  `(("check-links" . ,#'cmd-check-links)
    ("find-broken" . ,#'cmd-find-broken))

  :init
  (lambda (plugin)
    (format t "~&Link Checker plugin initialized~%")
    (format t "~&Auto-check enabled: ~A~%"
            (gethash "auto-check" (plugin-config plugin))))

  :cleanup
  (lambda (plugin)
    (format t "~&Link Checker plugin cleanup complete~%")))
