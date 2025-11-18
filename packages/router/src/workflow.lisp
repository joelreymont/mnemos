;;;; workflow.lisp
;;;; Workflow engine for multi-step operations

(in-package :hemis.router)

;;; ----------------------------------------------------------------------------
;;; Error Conditions
;;; ----------------------------------------------------------------------------

(define-condition workflow-execution-error (router-error)
  ((step :initarg :step :reader workflow-error-step))
  (:report (lambda (condition stream)
             (format stream "Workflow Execution Error at step ~A: ~A"
                     (workflow-error-step condition)
                     (router-error-message condition)))))

;;; ----------------------------------------------------------------------------
;;; Workflow Step Structure
;;; ----------------------------------------------------------------------------

(defstruct (workflow-step (:constructor %make-step))
  "A single step in a workflow."
  (id nil :type symbol)                    ; Step identifier
  (type :tool :type keyword)               ; :tool, :llm, :conditional, :parallel
  (action nil)                             ; Function or tool name
  (params nil :type list)                  ; Parameters (plist or function)
  (dependencies '() :type list)            ; List of step IDs this depends on
  (error-handler nil)                      ; Function to handle errors
  (description "" :type string))           ; Human-readable description

(defun make-step (id type action &key params dependencies error-handler description)
  "Create a workflow step."
  (%make-step :id id
              :type type
              :action action
              :params params
              :dependencies dependencies
              :error-handler error-handler
              :description (or description (format nil "~A step" id))))

;;; ----------------------------------------------------------------------------
;;; Workflow Structure
;;; ----------------------------------------------------------------------------

(defstruct (workflow (:constructor %make-workflow))
  "A workflow is a DAG of steps."
  (id nil :type symbol)                    ; Workflow identifier
  (steps '() :type list)                   ; List of workflow-step
  (initial-step nil :type symbol)          ; ID of first step
  (final-step nil :type symbol)            ; ID of last step
  (state (make-hash-table) :type hash-table) ; Execution state
  (results (make-hash-table) :type hash-table) ; Step results
  (description "" :type string))           ; Workflow description

(defun make-workflow (id steps &key initial-step final-step description)
  "Create a workflow from a list of steps."
  (let ((wf (%make-workflow :id id
                            :steps steps
                            :initial-step (or initial-step
                                              (workflow-step-id (first steps)))
                            :final-step (or final-step
                                            (workflow-step-id (car (last steps))))
                            :description (or description ""))))
    ;; Validate workflow
    (validate-workflow wf)
    wf))

;;; ----------------------------------------------------------------------------
;;; Workflow Validation
;;; ----------------------------------------------------------------------------

(defun validate-workflow (workflow)
  "Validate that a workflow is well-formed.
   Checks for cycles, missing dependencies, etc."
  ;; Check all steps have unique IDs
  (let ((ids (mapcar #'workflow-step-id (workflow-steps workflow))))
    (when (/= (length ids) (length (remove-duplicates ids)))
      (error 'router-error :message "Workflow has duplicate step IDs")))

  ;; Check all dependencies exist
  (dolist (step (workflow-steps workflow))
    (dolist (dep (workflow-step-dependencies step))
      (unless (find-step workflow dep)
        (error 'router-error
               :message (format nil "Step ~A depends on non-existent step ~A"
                                (workflow-step-id step) dep)))))

  ;; TODO: Check for cycles (would need topological sort)
  t)

(defun find-step (workflow step-id)
  "Find a step in a workflow by ID."
  (find step-id (workflow-steps workflow)
        :key #'workflow-step-id))

;;; ----------------------------------------------------------------------------
;;; Workflow Execution
;;; ----------------------------------------------------------------------------

(defun execute-workflow (workflow context)
  "Execute a workflow with the given context.
   Returns the result of the final step."
  (format t "~%Executing workflow: ~A~%" (workflow-id workflow))

  ;; Topologically sort steps
  (let ((sorted-steps (topological-sort-steps workflow)))

    ;; Execute each step in order
    (dolist (step sorted-steps)
      (execute-step workflow step context))

    ;; Return result of final step
    (gethash (workflow-final-step workflow)
             (workflow-results workflow))))

(defun execute-step (workflow step context)
  "Execute a single workflow step."
  (let ((step-id (workflow-step-id step)))
    (format t "  Executing step: ~A (~A)~%" step-id (workflow-step-description step))

    ;; Check if dependencies are complete
    (dolist (dep (workflow-step-dependencies step))
      (unless (gethash dep (workflow-state workflow))
        (error 'workflow-execution-error
               :step step-id
               :message (format nil "Dependency ~A not completed" dep))))

    ;; Execute based on type
    (handler-case
        (let ((result (case (workflow-step-type step)
                        (:tool
                         (execute-tool-step step workflow context))
                        (:llm
                         (execute-llm-step step workflow context))
                        (:conditional
                         (execute-conditional-step step workflow context))
                        (:parallel
                         (execute-parallel-step step workflow context))
                        (otherwise
                         (error 'workflow-execution-error
                                :step step-id
                                :message (format nil "Unknown step type: ~A"
                                                 (workflow-step-type step)))))))

          ;; Mark step as complete and store result
          (setf (gethash step-id (workflow-state workflow)) :complete)
          (setf (gethash step-id (workflow-results workflow)) result)
          result)

      (error (e)
        ;; Handle error - call error handler if present
        (if (workflow-step-error-handler step)
            (funcall (workflow-step-error-handler step) e workflow context)
            (error e))))))

;;; ----------------------------------------------------------------------------
;;; Step Type Executors
;;; ----------------------------------------------------------------------------

(defun execute-tool-step (step workflow context)
  "Execute a tool step.
   ACTION is a tool name, PARAMS is a plist or function."
  (let* ((tool-name (workflow-step-action step))
         (params (if (functionp (workflow-step-params step))
                     (funcall (workflow-step-params step) workflow context)
                     (workflow-step-params step))))

    ;; Placeholder: call tool via hemis.tools
    (format nil "Tool ~A called with ~S (placeholder)" tool-name params)))

(defun execute-llm-step (step workflow context)
  "Execute an LLM step.
   ACTION is a prompt template or function, PARAMS provides variables."
  (let* ((prompt (if (functionp (workflow-step-action step))
                     (funcall (workflow-step-action step) workflow context)
                     (workflow-step-action step)))
         (params (if (functionp (workflow-step-params step))
                     (funcall (workflow-step-params step) workflow context)
                     (workflow-step-params step))))

    ;; Placeholder: call LLM via hemis.llm
    (format nil "LLM query: ~A with params ~S (placeholder)" prompt params)))

(defun execute-conditional-step (step workflow context)
  "Execute a conditional step.
   ACTION is a predicate function that returns next step ID."
  (let ((next-step-id (funcall (workflow-step-action step) workflow context)))
    (format nil "Conditional branched to: ~A" next-step-id)))

(defun execute-parallel-step (step workflow context)
  "Execute multiple steps in parallel.
   ACTION is a list of step IDs to execute concurrently."
  ;; For now, execute sequentially (true parallel would need threads)
  (let ((step-ids (workflow-step-action step))
        (results '()))
    (dolist (step-id step-ids)
      (let ((parallel-step (find-step workflow step-id)))
        (when parallel-step
          (push (execute-step workflow parallel-step context) results))))
    (nreverse results)))

;;; ----------------------------------------------------------------------------
;;; Topological Sort
;;; ----------------------------------------------------------------------------

(defun topological-sort-steps (workflow)
  "Sort workflow steps in execution order (topological sort).
   Simple implementation using Kahn's algorithm."
  (let ((steps (workflow-steps workflow))
        (in-degree (make-hash-table))
        (sorted '())
        (queue '()))

    ;; Calculate in-degree for each step
    (dolist (step steps)
      (setf (gethash (workflow-step-id step) in-degree) 0))

    (dolist (step steps)
      (dolist (dep (workflow-step-dependencies step))
        (incf (gethash dep in-degree 0))))

    ;; Find steps with no dependencies
    (dolist (step steps)
      (when (= (gethash (workflow-step-id step) in-degree) 0)
        (push step queue)))

    ;; Process queue
    (loop while queue
          do (let ((step (pop queue)))
               (push step sorted)
               ;; For each dependent step, decrease in-degree
               (dolist (other-step steps)
                 (when (member (workflow-step-id step)
                               (workflow-step-dependencies other-step))
                   (decf (gethash (workflow-step-id other-step) in-degree))
                   (when (= (gethash (workflow-step-id other-step) in-degree) 0)
                     (push other-step queue))))))

    ;; Return in execution order
    (nreverse sorted)))

;;; ----------------------------------------------------------------------------
;;; Workflow Templates
;;; ----------------------------------------------------------------------------

(defparameter *workflow-templates*
  (make-hash-table :test 'eq)
  "Registry of predefined workflow templates.")

(defmacro defworkflow (name description &body steps)
  "Define a reusable workflow template."
  `(setf (gethash ',name *workflow-templates*)
         (lambda (params)
           (make-workflow ',name
                          (list ,@steps)
                          :description ,description))))

;; Example workflow templates

(defworkflow search-and-explain
    "Search for code and explain it with LLM"
  (make-step 'search :tool "code/search"
             :params '(:query target)
             :description "Search for code")
  (make-step 'explain :llm "Explain the following code"
             :params '(:code result-from-search)
             :dependencies '(search)
             :description "Explain search results"))

(defworkflow lookup-and-usage
    "Lookup symbol definition and find usage sites"
  (make-step 'lookup :tool "symbol/lookup"
             :params '(:symbol target)
             :description "Lookup symbol definition")
  (make-step 'usage :tool "symbol/references"
             :params '(:symbol target)
             :dependencies '(lookup)
             :description "Find symbol usage")
  (make-step 'summarize :llm "Summarize symbol definition and usage"
             :params '(:definition result-from-lookup
                       :usage result-from-usage)
             :dependencies '(lookup usage)
             :description "Summarize findings"))

;;; ----------------------------------------------------------------------------
;;; Template Instantiation
;;; ----------------------------------------------------------------------------

(defun instantiate-workflow (template-name params)
  "Instantiate a workflow from a template with parameters."
  (let ((template (gethash template-name *workflow-templates*)))
    (unless template
      (error 'router-error
             :message (format nil "Unknown workflow template: ~A" template-name)))
    (funcall template params)))

(defun list-workflow-templates ()
  "List all available workflow templates."
  (loop for key being the hash-keys of *workflow-templates*
        collect key))
