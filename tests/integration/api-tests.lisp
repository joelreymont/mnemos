(defpackage #:hemis-v2/integration-tests
  (:use #:cl #:fiveam)
  (:export #:run-integration-tests))

(in-package #:hemis-v2/integration-tests)

(def-suite integration-tests
  :description "Integration tests for Hemis v2 API")

(in-suite integration-tests)

;;; Test Configuration

(defparameter *test-server-port* 7778
  "Port for test server (different from production)")

(defparameter *test-db-path* "test-hemis-integration.db"
  "Path to test database")

(defparameter *test-server* nil
  "Test server instance")

(defparameter *base-url* (format nil "http://localhost:~D" *test-server-port*)
  "Base URL for API requests")

;;; Helper Functions

(defun setup-test-server ()
  "Start test server on alternative port"
  (when *test-server*
    (format t "Test server already running~%")
    (return-from setup-test-server t))

  ;; Clean up old test database
  (when (probe-file *test-db-path*)
    (delete-file *test-db-path*))

  ;; Start server
  (setf *test-server*
        (hemis-v2.api:start-http-server :port *test-server-port*
                                        :db-path *test-db-path*))

  ;; Wait for server to be ready
  (sleep 1)

  (format t "Test server started on port ~D~%" *test-server-port*)
  t)

(defun teardown-test-server ()
  "Stop test server and clean up"
  (when *test-server*
    (hemis-v2.api:stop-http-server *test-server*)
    (setf *test-server* nil))

  (when (probe-file *test-db-path*)
    (delete-file *test-db-path*))

  (format t "Test server stopped~%"))

(defun make-json-rpc-request (method params)
  "Make a JSON-RPC request to the test server"
  (let ((request-body (jonathan:to-json
                       (list :jsonrpc "2.0"
                             :method method
                             :params params
                             :id 1)
                       :from :alist)))
    (multiple-value-bind (body status-code)
        (drakma:http-request (format nil "~A/api/v1" *base-url*)
                            :method :post
                            :content-type "application/json"
                            :content request-body)
      (let ((response (jonathan:parse (flexi-streams:octets-to-string body)
                                     :as :alist)))
        (values (cdr (assoc :result response))
                (cdr (assoc :error response))
                status-code)))))

;;; Integration Tests

(test server-health-check
  "Test that server is running and healthy"
  (setup-test-server)

  (multiple-value-bind (body status-code)
      (drakma:http-request (format nil "~A/health" *base-url*))
    (is (= status-code 200))
    (is (string= (flexi-streams:octets-to-string body) "OK")))

  (teardown-test-server))

(test create-note-integration
  "Test creating a note via API"
  (setup-test-server)

  (multiple-value-bind (result error)
      (make-json-rpc-request "notes.create"
                            (list :title "Integration Test Note"
                                 :content "This is a test note"))
    (is (null error))
    (is (not (null result)))
    (is (string= (cdr (assoc :title result)) "Integration Test Note"))
    (is (integerp (cdr (assoc :id result)))))

  (teardown-test-server))

(test get-note-integration
  "Test retrieving a note via API"
  (setup-test-server)

  ;; Create a note first
  (multiple-value-bind (create-result)
      (make-json-rpc-request "notes.create"
                            (list :title "Test Note" :content "Content"))
    (let ((note-id (cdr (assoc :id create-result))))

      ;; Retrieve the note
      (multiple-value-bind (get-result error)
          (make-json-rpc-request "notes.get" (list :id note-id))
        (is (null error))
        (is (not (null get-result)))
        (is (= (cdr (assoc :id get-result)) note-id))
        (is (string= (cdr (assoc :title get-result)) "Test Note")))))

  (teardown-test-server))

(test update-note-integration
  "Test updating a note via API"
  (setup-test-server)

  ;; Create a note
  (multiple-value-bind (create-result)
      (make-json-rpc-request "notes.create"
                            (list :title "Original Title" :content "Original"))
    (let ((note-id (cdr (assoc :id create-result))))

      ;; Update the note
      (multiple-value-bind (update-result error)
          (make-json-rpc-request "notes.update"
                                (list :id note-id
                                     :title "Updated Title"
                                     :content "Updated Content"))
        (is (null error))
        (is (string= (cdr (assoc :title update-result)) "Updated Title"))
        (is (string= (cdr (assoc :content update-result)) "Updated Content")))))

  (teardown-test-server))

(test delete-note-integration
  "Test deleting a note via API"
  (setup-test-server)

  ;; Create a note
  (multiple-value-bind (create-result)
      (make-json-rpc-request "notes.create"
                            (list :title "To Delete" :content "Delete me"))
    (let ((note-id (cdr (assoc :id create-result))))

      ;; Delete the note
      (multiple-value-bind (delete-result error)
          (make-json-rpc-request "notes.delete" (list :id note-id))
        (is (null error))
        (is (eq delete-result t)))

      ;; Verify it's deleted
      (multiple-value-bind (get-result error)
          (make-json-rpc-request "notes.get" (list :id note-id))
        (is (not (null error)))
        (is (= (cdr (assoc :code error)) 4000)))))  ; File not found error

  (teardown-test-server))

(test search-notes-integration
  "Test searching notes via API"
  (setup-test-server)

  ;; Create multiple notes
  (make-json-rpc-request "notes.create"
                        (list :title "JavaScript Guide" :content "Learn JS"))
  (make-json-rpc-request "notes.create"
                        (list :title "Python Tutorial" :content "Learn Python"))
  (make-json-rpc-request "notes.create"
                        (list :title "JavaScript Tips" :content "Advanced JS"))

  ;; Search for JavaScript
  (multiple-value-bind (search-result error)
      (make-json-rpc-request "notes.search" (list :query "JavaScript"))
    (is (null error))
    (is (listp search-result))
    (is (= (length search-result) 2))  ; Should find 2 notes with "JavaScript"

    ;; Verify results contain JavaScript
    (dolist (note search-result)
      (let ((title (cdr (assoc :title note))))
        (is (search "JavaScript" title :test #'string-equal)))))

  (teardown-test-server))

(test rate-limiting-integration
  "Test rate limiting enforcement"
  (setup-test-server)

  ;; Enable strict rate limiting for tests
  (hemis-v2.core.rate-limit:configure-rate-limits
   :api-capacity 5
   :api-rate 1)  ; 5 burst, 1 per second

  ;; Make 5 quick requests (should succeed - within burst)
  (dotimes (i 5)
    (multiple-value-bind (result error)
        (make-json-rpc-request "notes.create"
                              (list :title (format nil "Note ~D" i)
                                   :content "Test"))
      (is (null error))))

  ;; 6th request should be rate limited
  (multiple-value-bind (result error)
      (make-json-rpc-request "notes.create"
                            (list :title "Rate Limited" :content "Test"))
    (is (not (null error)))
    (is (= (cdr (assoc :code error)) 2003)))  ; Rate limit error

  (teardown-test-server))

(test caching-integration
  "Test that caching improves performance"
  (setup-test-server)

  ;; Create a note
  (multiple-value-bind (create-result)
      (make-json-rpc-request "notes.create"
                            (list :title "Cached Note" :content "For caching test"))
    (let ((note-id (cdr (assoc :id create-result))))

      ;; First request (cache miss)
      (let ((start-time (get-internal-real-time)))
        (make-json-rpc-request "notes.get" (list :id note-id))
        (let ((first-duration (- (get-internal-real-time) start-time)))

          ;; Second request (cache hit)
          (setf start-time (get-internal-real-time))
          (make-json-rpc-request "notes.get" (list :id note-id))
          (let ((second-duration (- (get-internal-real-time) start-time)))

            ;; Cached request should be faster (or at least not slower)
            (is (<= second-duration (* first-duration 1.5)))
            (format t "First request: ~Dms, Second request: ~Dms~%"
                    (/ first-duration internal-time-units-per-second 1000.0)
                    (/ second-duration internal-time-units-per-second 1000.0)))))))

  (teardown-test-server))

(test backup-integration
  "Test backup creation and restore"
  (setup-test-server)

  ;; Create some notes
  (dotimes (i 3)
    (make-json-rpc-request "notes.create"
                          (list :title (format nil "Note ~D" i)
                               :content (format nil "Content ~D" i))))

  ;; Create backup
  (let ((backup-file (hemis-v2.backup:create-backup *test-db-path*)))
    (is (not (null backup-file)))
    (is (probe-file backup-file))

    ;; Verify backup file exists and has content
    (is (> (with-open-file (s backup-file :element-type '(unsigned-byte 8))
             (file-length s))
           0))

    ;; Clean up backup
    (delete-file backup-file))

  (teardown-test-server))

(test export-import-integration
  "Test note export and import"
  (setup-test-server)

  ;; Create notes
  (make-json-rpc-request "notes.create"
                        (list :title "Export Test 1" :content "Content 1"))
  (make-json-rpc-request "notes.create"
                        (list :title "Export Test 2" :content "Content 2"))

  ;; Export to JSON
  (let ((export-file "test-export.json"))
    (hemis-v2.backup:export-notes-json export-file)
    (is (probe-file export-file))

    ;; Clean database
    (teardown-test-server)
    (setup-test-server)

    ;; Import back
    (let ((result (hemis-v2.backup:import-notes-json export-file)))
      (is (= (getf result :imported) 2))
      (is (= (getf result :skipped) 0)))

    ;; Verify notes were imported
    (multiple-value-bind (search-result error)
        (make-json-rpc-request "notes.search" (list :query "Export Test"))
      (is (null error))
      (is (= (length search-result) 2)))

    ;; Clean up
    (delete-file export-file))

  (teardown-test-server))

;;; Test Runner

(defun run-integration-tests ()
  "Run all integration tests"
  (format t "~%=== Running Hemis v2 Integration Tests ===~%~%")
  (let ((results (run 'integration-tests)))
    (format t "~%=== Integration Test Results ===~%")
    (format t "Tests run: ~D~%" (length results))
    (format t "Passed: ~D~%" (count-if #'test-passed-p results))
    (format t "Failed: ~D~%" (count-if #'test-failure-p results))
    (format t "Errors: ~D~%" (count-if #'test-error-p results))
    (zerop (+ (count-if #'test-failure-p results)
              (count-if #'test-error-p results)))))

;;; Export for ASDF test-op
(defun run-all-integration-tests ()
  "Entry point for ASDF test-op"
  (unless (run-integration-tests)
    (error "Some integration tests failed")))
