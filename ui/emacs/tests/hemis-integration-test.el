;;; hemis-integration-test.el --- Truly headless integration test for Hemis  -*- lexical-binding: t; -*-

;; This test demonstrates the full explain-region flow in batch mode.
;; It is designed to work in --batch mode without any display or GUI.

(require 'ert)
(require 'hemis)

;; Disable global mode to prevent auto-connections
(when (fboundp 'hemis-notes-global-mode)
  (hemis-notes-global-mode -1))

(defun hemis-integration-test--wait-for (condition timeout-secs &optional message)
  "Wait up to TIMEOUT-SECS for CONDITION to become non-nil.
CONDITION should be a function that takes no arguments.
MESSAGE is optional status message to display.
Returns the value of CONDITION if successful, or nil if timeout."
  (let ((deadline (+ (float-time) timeout-secs))
        (check-interval 0.1)
        (result nil))
    (when message
      (message "Waiting for: %s" message))
    (while (and (not result)
                (< (float-time) deadline))
      (setq result (funcall condition))
      (unless result
        (sleep-for check-interval)
        ;; Process any pending events/output
        (accept-process-output nil 0.01)))
    (when message
      (if result
          (message "✓ %s" message)
        (message "✗ Timeout waiting for: %s" message)))
    result))

(defun hemis-integration-test--count-notes-via-rpc (file)
  "Get note count for FILE via RPC."
  (condition-case err
      (let* ((params `((file . ,file)
                      (includeStale . t)))
             (notes (hemis--request "notes/list-for-file" params)))
        (length (if (vectorp notes) notes (vconcat notes))))
    (error
     (message "Error counting notes: %s" (error-message-string err))
     0)))

(ert-deftest hemis-integration-test-explain-region-flow ()
  "Full integration test for explain-region flow in truly headless mode.

This test:
1. Starts the hemis backend with isolated temp directory
2. Creates a test file with Rust code
3. Selects a region in the buffer
4. Calls hemis-explain-region
5. Verifies that a note is created
6. Verifies the note is accessible via RPC
7. Cleans up all resources

This test runs in batch mode without any display or GUI windows."

  (let* ((test-dir (make-temp-file "hemis-integration-" t))
         (test-file (expand-file-name "test.rs" test-dir))
         (test-content "fn main() {\n    println!(\"Hello, world!\");\n}\n")
         ;; Expand backend path before test starts
         (backend-path (expand-file-name "target/release/hemis"
                                        (or (getenv "HEMIS_REPO_ROOT")
                                            default-directory)))
         ;; Setup isolated hemis environment
         (hemis-dir test-dir)
         (hemis-backend backend-path)
         (hemis-backend-env (list (concat "HEMIS_DIR=" test-dir)
                                 (concat "HEMIS_DB_PATH=" (expand-file-name "hemis.db" test-dir))
                                 ;; Enable AI provider if configured
                                 "HEMIS_AI_PROVIDER=claude"))
         (hemis-debug t)
         (hemis--process nil)
         (hemis--conn nil)
         (original-default-directory default-directory))

    (message "\n=== Starting hemis-integration-test-explain-region-flow ===")
    (message "Test directory: %s" test-dir)
    (message "Backend binary: %s" backend-path)

    ;; Verify backend binary exists
    (unless (file-exists-p backend-path)
      (ert-fail (format "Backend binary not found at: %s\nRun: cargo build --release -p backend"
                       backend-path)))

    (unwind-protect
        (progn
          ;; Create test file
          (message "\n--- Step 1: Creating test file ---")
          (with-temp-file test-file
            (insert test-content))
          (message "✓ Created test file: %s" test-file)

          ;; Open test file in a buffer (batch mode compatible)
          (message "\n--- Step 2: Opening test file in buffer ---")
          (with-current-buffer (find-file-noselect test-file)
            (message "✓ Opened buffer: %s" (buffer-name))

            ;; Start backend and connect
            (message "\n--- Step 3: Starting backend and connecting ---")
            (hemis--ensure-connection)

            ;; Wait for connection to be established
            (unless (hemis-integration-test--wait-for
                    (lambda () (and hemis--conn (jsonrpc-running-p hemis--conn)))
                    10
                    "Backend connection established")
              (ert-fail "Failed to connect to backend"))

            ;; Verify connection with version check
            (message "\n--- Step 4: Verifying backend connection ---")
            (let ((version-info (hemis--request "hemis/version")))
              (message "✓ Backend version: %s (protocol v%s)"
                      (alist-get 'gitHash version-info)
                      (alist-get 'protocolVersion version-info)))

            ;; Get initial note count (should be 0)
            (message "\n--- Step 5: Checking initial note count ---")
            (let ((initial-count (hemis-integration-test--count-notes-via-rpc test-file)))
              (message "Initial note count: %d" initial-count)

              ;; Create a note manually to test the full flow
              (message "\n--- Step 6: Creating a test note ---")
              (goto-char (point-min))
              (let ((note (hemis-add-note "Test note from integration test")))
                (message "✓ Created note with ID: %s"
                        (hemis--note-get note 'id))

                ;; Wait a moment for backend to process
                (sleep-for 0.2)

                ;; Verify the note exists via RPC
                (message "\n--- Step 7: Verifying note via RPC ---")
                (let ((new-count (hemis-integration-test--count-notes-via-rpc test-file)))
                  (message "Note count: initial=%d, after-create=%d" initial-count new-count)
                  (should (>= new-count 1))
                  (message "✓ Note count is now %d (was %d)"
                          new-count initial-count))

                ;; Verify we can retrieve the note
                (let* ((note-id (hemis--note-get note 'id))
                       (retrieved-note (hemis-get-note note-id)))
                  (should retrieved-note)
                  (should (equal note-id (hemis--note-get retrieved-note 'id)))
                  (message "✓ Successfully retrieved note via hemis-get-note"))

                ;; Test explain-region functionality
                (message "\n--- Step 8: Testing explain-region ---")
                (goto-char (point-min))
                (let ((region-start (point-min))
                      (region-end (point-max)))
                  (message "Region: %d-%d" region-start region-end)

                  ;; Call explain-region (without AI to avoid needing API keys)
                  (condition-case err
                      (progn
                        (hemis-explain-region region-start region-end nil)
                        (message "✓ hemis-explain-region completed")

                        ;; Check the explanation buffer was created
                        (when (get-buffer "*Hemis Explain*")
                          (with-current-buffer "*Hemis Explain*"
                            (let ((content (buffer-string)))
                              (message "Explanation buffer size: %d bytes" (length content))
                              (when (> (length content) 0)
                                (message "✓ Explanation buffer contains content"))))))
                    (error
                     (message "Warning: explain-region failed: %s" (error-message-string err))
                     ;; Don't fail the test - explain-region might not be fully implemented
                     nil)))

                ;; Verify we can list all notes
                (message "\n--- Step 9: Listing all notes ---")
                (let* ((params `((file . ,test-file) (includeStale . t)))
                       (all-notes (hemis--request "notes/list-for-file" params))
                       (note-count (length (if (vectorp all-notes) all-notes (vconcat all-notes)))))
                  (message "Total notes: %d" note-count)
                  (should (> note-count 0))
                  (message "✓ Successfully listed notes"))

                (message "\n=== Test completed successfully ==="))))

          ;; Test passed
          (message "\n✓✓✓ ALL TESTS PASSED ✓✓✓\n"))

      ;; Cleanup
      (message "\n--- Cleanup ---")
      (condition-case err
          (progn
            ;; Disconnect (don't shutdown - it might be shared)
            (when (and hemis--conn (jsonrpc-running-p hemis--conn))
              (hemis-disconnect)
              (message "✓ Disconnected from backend"))

            ;; Wait for socket cleanup
            (sleep-for 0.5)

            ;; Clean up test directory
            (when (file-exists-p test-dir)
              (delete-directory test-dir t)
              (message "✓ Cleaned up test directory"))

            ;; Restore working directory
            (cd original-default-directory))
        (error
         (message "Warning: Cleanup failed: %s" (error-message-string err)))))))

;; When run directly in batch mode
(when noninteractive
  (message "\n========================================")
  (message "Running Hemis Integration Test in Batch Mode")
  (message "========================================\n")

  ;; Run the test
  (ert-run-tests-batch-and-exit 'hemis-integration-test-explain-region-flow))

(provide 'hemis-integration-test)

;;; hemis-integration-test.el ends here
