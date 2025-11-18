(defpackage #:hemis.workspace
  (:use #:cl #:hemis.core)
  (:import-from #:uiop
                #:getcwd
                #:directory-exists-p
                #:file-exists-p
                #:directory-files
                #:subdirectories)
  (:export
   ;; Main workspace functions
   #:create-workspace
   #:load-workspace
   #:save-workspace
   #:add-project
   #:remove-project
   #:list-projects

   ;; Data structures
   #:workspace
   #:make-workspace
   #:workspace-name
   #:workspace-root
   #:workspace-projects
   #:workspace-config

   #:project
   #:make-project
   #:project-name
   #:project-path
   #:project-language
   #:project-type
   #:project-dependencies

   ;; Workspace detection
   #:detect-workspace-type
   #:is-monorepo-p
   #:find-sub-projects

   ;; Analysis across workspace
   #:analyze-workspace
   #:workspace-statistics
   #:workspace-dependencies
   #:workspace-quality-score

   ;; Configuration
   #:load-workspace-config
   #:save-workspace-config))
