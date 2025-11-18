;;;; package.lisp
;;;; Package definition for hemis.core

(defpackage :hemis.core
  (:use :cl)
  (:export
   ;; Types
   #:project-id
   #:file-path
   #:line-number
   #:column-number
   #:source-position
   #:source-range
   #:location
   #:make-source-position
   #:make-source-range
   #:make-location
   #:pos-line
   #:pos-column
   #:range-start
   #:range-end
   #:loc-file-path
   #:loc-range
   #:source-position=
   #:source-position<
   #:range-contains-position
   #:range-overlaps

   ;; Symbol info
   #:symbol-info
   #:make-symbol-info
   #:symbol-info-name
   #:symbol-info-kind
   #:symbol-info-location
   #:symbol-info-docstring
   #:symbol-info-signature
   #:symbol-info-metadata

   ;; Utilities
   #:ensure-string
   #:ensure-keyword
   #:string-empty-p
   #:join-strings
   #:split-string
   #:safe-read-from-string

   ;; File utilities
   #:file-exists-p
   #:directory-exists-p
   #:ensure-directory-exists
   #:relative-path
   #:absolute-path

   ;; Hash table utilities
   #:make-string-hash-table
   #:hash-keys
   #:hash-values
   #:generate-id

   ;; Error conditions
   #:hemis-error
   #:hemis-file-error
   #:hemis-config-error
   #:hemis-index-error

   ;; Logging
   #:log-info
   #:log-warn
   #:log-error
   #:log-debug

   ;; Time utilities
   #:timestamp
   #:format-timestamp))
