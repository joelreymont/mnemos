(defpackage #:hemis.deps
  (:use #:cl #:hemis.core)
  (:import-from #:uiop
                #:directory-files
                #:subdirectories
                #:getcwd)
  (:import-from #:cl-ppcre
                #:scan
                #:scan-to-strings
                #:split)
  (:import-from #:hemis.stats
                #:get-language-from-extension
                #:is-excluded-directory-p)
  (:export
   ;; Main analysis functions
   #:analyze-dependencies
   #:build-dependency-graph
   #:generate-dependency-report

   ;; Data structures
   #:dependency-graph
   #:make-dependency-graph
   #:graph-nodes
   #:graph-edges
   #:graph-file-map

   #:dependency-node
   #:make-dependency-node
   #:node-id
   #:node-path
   #:node-language
   #:node-imports
   #:node-exports
   #:node-dependents
   #:node-dependencies

   #:dependency-edge
   #:make-dependency-edge
   #:edge-from
   #:edge-to
   #:edge-type
   #:edge-symbols

   ;; Graph analysis
   #:find-circular-dependencies
   #:find-orphaned-modules
   #:find-hub-modules
   #:calculate-coupling-score
   #:get-dependency-tree
   #:get-reverse-dependency-tree

   ;; Import/export extraction
   #:extract-imports
   #:extract-exports
   #:resolve-import-path

   ;; Metrics
   #:node-fan-in
   #:node-fan-out
   #:node-instability
   #:graph-average-coupling
   #:graph-max-depth

   ;; Visualization
   #:export-to-dot
   #:export-to-json
   #:format-dependency-report))
