;;;; run-notes-tests.lisp
;;;; Standalone test runner for notes functionality

(load "~/quicklisp/setup.lisp")
(asdf:load-asd "/Users/joel/Work/hemis/packages/backend/hemis.asd")
(ql:quickload :hemis)

;;; Test database cleanup
(defun clean-test-database ()
  "Clean up test database before running tests."
  (when (probe-file hemis.storage:*db-path*)
    (delete-file hemis.storage:*db-path*))
  (hemis.storage:initialize-db))

;;; Test: Note creation
(defun test-note-creation ()
  (format t "~%=== Testing Note Creation ===~%")
  (clean-test-database)

  (let ((note-id (hemis.storage:create-note
                  (list :|title| "Test Note"
                        :|content| "This is a test"
                        :|color| "yellow"
                        :|filePath| "/test/file.lisp"
                        :|tags| (list "test" "demo")))))
    (if (and note-id (numberp note-id))
        (format t "✓ Note created with ID: ~A~%" note-id)
        (format t "✗ Failed to create note~%")))
  t)

;;; Test: Note retrieval
(defun test-note-retrieval ()
  (format t "~%=== Testing Note Retrieval ===~%")
  (clean-test-database)

  (let* ((note-id (hemis.storage:create-note
                   (list :|title| "Test Note"
                         :|content| "Content here"
                         :|color| "blue"
                         :|filePath| "/test/file.lisp")))
         (retrieved (hemis.storage:get-note note-id)))
    (if (and retrieved
             (string= (getf retrieved :|title|) "Test Note")
             (string= (getf retrieved :|color|) "blue"))
        (format t "✓ Note retrieved successfully~%")
        (format t "✗ Failed to retrieve note~%")))
  t)

;;; Test: Note listing
(defun test-note-listing ()
  (format t "~%=== Testing Note Listing ===~%")
  (clean-test-database)

  ;; Create multiple notes
  (hemis.storage:create-note
   (list :|title| "Note 1"
         :|content| "Content 1"
         :|filePath| "/test/file1.lisp"))
  (hemis.storage:create-note
   (list :|title| "Note 2"
         :|content| "Content 2"
         :|filePath| "/test/file1.lisp"))
  (hemis.storage:create-note
   (list :|title| "Note 3"
         :|content| "Content 3"
         :|filePath| "/test/file2.lisp"))

  ;; List all notes
  (let ((all-notes (hemis.storage:list-notes (list))))
    (if (= (length all-notes) 3)
        (format t "✓ Listed all notes (3)~%")
        (format t "✗ Expected 3 notes, got ~A~%" (length all-notes))))

  ;; List notes for specific file
  (let ((file-notes (hemis.storage:list-notes
                     (list :|filePath| "/test/file1.lisp"))))
    (if (= (length file-notes) 2)
        (format t "✓ Filtered notes by file (2)~%")
        (format t "✗ Expected 2 notes for file1, got ~A~%" (length file-notes))))
  t)

;;; Test: Note search
(defun test-note-search ()
  (format t "~%=== Testing Note Search ===~%")
  (clean-test-database)

  (hemis.storage:create-note
   (list :|title| "Important Feature"
         :|content| "This describes an important feature"
         :|filePath| "/test/file.lisp"))
  (hemis.storage:create-note
   (list :|title| "Bug Fix"
         :|content| "Fixed the critical bug"
         :|filePath| "/test/file.lisp"))

  ;; Search for "feature"
  (let ((results (hemis.storage:search-notes "feature")))
    (if (= (length results) 1)
        (format t "✓ Search found 1 note for 'feature'~%")
        (format t "✗ Expected 1 result, got ~A~%" (length results))))

  ;; Search for "bug"
  (let ((results (hemis.storage:search-notes "bug")))
    (if (= (length results) 1)
        (format t "✓ Search found 1 note for 'bug'~%")
        (format t "✗ Expected 1 result, got ~A~%" (length results))))
  t)

;;; Test: Note links
(defun test-note-links ()
  (format t "~%=== Testing Note Links ===~%")
  (clean-test-database)

  ;; Create first note
  (let* ((note1-id (hemis.storage:create-note
                    (list :|title| "First Note"
                          :|content| "This is the first note"
                          :|filePath| "/test/file.lisp")))
         ;; Create second note with link to first
         (note2-id (hemis.storage:create-note
                    (list :|title| "Second Note"
                          :|content| (format nil "This links to [[First Note]id://~A]" note1-id)
                          :|filePath| "/test/file.lisp")))
         ;; Retrieve both notes
         (note1 (hemis.storage:get-note note1-id))
         (note2 (hemis.storage:get-note note2-id)))

    ;; Check that note2 has note1 in its linkedNotes
    (let ((linked-notes (getf note2 :|linkedNotes|)))
      (if (and linked-notes
               (= (length linked-notes) 1)
               (= (getf (first linked-notes) :|id|) note1-id))
          (format t "✓ Note links extracted correctly~%")
          (format t "✗ Failed to extract note links~%")))

    ;; Check that note1 has note2 in its backlinks
    (let ((backlinks (getf note1 :|backlinks|)))
      (if (and backlinks
               (= (length backlinks) 1)
               (= (getf (first backlinks) :|id|) note2-id))
          (format t "✓ Backlinks work correctly~%")
          (format t "✗ Failed to create backlinks~%"))))
  t)

;;; Test: Note update
(defun test-note-update ()
  (format t "~%=== Testing Note Update ===~%")
  (clean-test-database)

  (let* ((note-id (hemis.storage:create-note
                   (list :|title| "Original Title"
                         :|content| "Original content"
                         :|filePath| "/test/file.lisp")))
         (updated (hemis.storage:update-note
                   (list :|id| note-id
                         :|title| "Updated Title"
                         :|content| "Updated content")))
         (retrieved (hemis.storage:get-note note-id)))
    (if (and updated
             (string= (getf retrieved :|title|) "Updated Title")
             (string= (getf retrieved :|content|) "Updated content"))
        (format t "✓ Note updated successfully~%")
        (format t "✗ Failed to update note~%")))
  t)

;;; Test: Note deletion
(defun test-note-deletion ()
  (format t "~%=== Testing Note Deletion ===~%")
  (clean-test-database)

  (let* ((note-id (hemis.storage:create-note
                   (list :|title| "To Be Deleted"
                         :|content| "This will be deleted"
                         :|filePath| "/test/file.lisp")))
         (deleted (hemis.storage:delete-note note-id))
         (retrieved (hemis.storage:get-note note-id)))
    (if (and deleted (null retrieved))
        (format t "✓ Note deleted successfully~%")
        (format t "✗ Failed to delete note~%")))
  t)

;;; Test: Link extraction
(defun test-link-extraction ()
  (format t "~%=== Testing Link Extraction ===~%")

  (let ((content1 "This has a [[Link]id://123] in it")
        (content2 "Multiple [[First]id://1] and [[Second]id://2] links")
        (content3 "No links here"))

    (let ((links1 (hemis.storage:extract-note-links content1)))
      (if (and (= (length links1) 1)
               (= (first links1) 123))
          (format t "✓ Extracted single link~%")
          (format t "✗ Failed to extract single link~%")))

    (let ((links2 (hemis.storage:extract-note-links content2)))
      (if (and (= (length links2) 2)
               (= (first links2) 1)
               (= (second links2) 2))
          (format t "✓ Extracted multiple links~%")
          (format t "✗ Failed to extract multiple links~%")))

    (let ((links3 (hemis.storage:extract-note-links content3)))
      (if (= (length links3) 0)
          (format t "✓ No false positives~%")
          (format t "✗ Found links where there are none~%"))))
  t)

;;; Run all notes tests
(defun run-all-tests ()
  "Run all notes-related tests."
  (format t "~%╔════════════════════════════════════════╗~%")
  (format t "║     HEMIS NOTES DATABASE TESTS         ║~%")
  (format t "╚════════════════════════════════════════╝~%")

  (test-note-creation)
  (test-note-retrieval)
  (test-note-listing)
  (test-note-search)
  (test-note-links)
  (test-note-update)
  (test-note-deletion)
  (test-link-extraction)

  (format t "~%╔════════════════════════════════════════╗~%")
  (format t "║        ALL NOTES TESTS COMPLETE        ║~%")
  (format t "╚════════════════════════════════════════╝~%")
  t)

;; Run tests
(run-all-tests)
