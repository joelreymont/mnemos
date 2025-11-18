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

   ;; Logging - basic functions (backward compatible)
   #:log-info
   #:log-warn
   #:log-error
   #:log-debug

   ;; Enhanced logging
   #:*log-format*
   #:*log-file*
   #:*log-max-size*
   #:*log-keep-count*
   #:*module-log-levels*
   #:set-log-level
   #:get-log-level
   #:log-trace
   #:log-debug-module
   #:log-info-module
   #:log-warn-module
   #:log-error-module
   #:log-fatal
   #:write-log
   #:log-with-context
   #:with-timing
   #:initialize-logging
   #:tail-log
   #:grep-log

   ;; Monitoring and health checks
   #:record-metric
   #:get-metric
   #:get-metric-history
   #:clear-metrics
   #:collect-system-metrics
   #:record-request
   #:record-error
   #:get-request-stats
   #:register-health-check
   #:run-all-health-checks
   #:health-check-response
   #:initialize-monitoring
   #:enable-profiling
   #:disable-profiling
   #:reset-profiling
   #:with-profiling
   #:get-profile-report
   #:print-profile-report

   ;; Error handling and recovery
   #:transient-error-p
   #:permanent-error-p
   #:with-retry
   #:with-circuit-breaker
   #:with-timeout
   #:with-fallback
   #:try-all
   #:with-error-handling
   #:get-circuit-breaker
   #:get-error-stats
   #:clear-error-stats
   #:record-error-stats
   #:initialize-error-handling

   ;; Performance and optimization
   #:benchmark
   #:print-benchmark-result
   #:run-benchmarks
   #:make-cache
   #:cache-get
   #:cache-put
   #:cache-clear
   #:cache-stats
   #:with-cache
   #:*symbol-cache*
   #:*file-cache*
   #:*query-cache*
   #:make-memory-pool
   #:pool-acquire
   #:pool-release
   #:pool-clear
   #:pool-stats
   #:measure-memory
   #:with-memory-measurement
   #:format-bytes
   #:format-duration
   #:with-performance-monitoring
   #:get-performance-report
   #:print-performance-report
   #:clear-performance-monitors
   #:initialize-performance

   ;; Security and validation
   #:valid-string-p
   #:valid-integer-p
   #:valid-keyword-p
   #:valid-list-p
   #:validate-input
   #:with-validated-input
   #:normalize-path
   #:safe-path-p
   #:with-safe-path
   #:make-rate-limiter
   #:check-rate-limit
   #:record-request
   #:with-rate-limit
   #:*api-rate-limiter*
   #:*search-rate-limiter*
   #:*index-rate-limiter*
   #:initialize-security

   ;; Time utilities
   #:timestamp
   #:format-timestamp))
