(defpackage #:hemis-v2/tests
  (:use #:cl #:fiveam)
  (:import-from #:hemis-v2.notes)
  (:import-from #:hemis-v2.tags)
  (:export #:run-all-tests))

(in-package #:hemis-v2/tests)

(def-suite hemis-v2-tests
  :description "Test suite for Hemis v2")

(def-suite database-tests
  :description "Database initialization and schema tests"
  :in hemis-v2-tests)

(def-suite note-tests
  :description "Note CRUD operation tests"
  :in hemis-v2-tests)

(def-suite linking-tests
  :description "Note linking tests"
  :in hemis-v2-tests)

(def-suite tag-tests
  :description "Tag hierarchy tests"
  :in hemis-v2-tests)

(def-suite search-tests
  :description "Search functionality tests"
  :in hemis-v2-tests)

(defun run-all-tests ()
  "Run all Hemis v2 tests"
  (run! 'hemis-v2-tests))
