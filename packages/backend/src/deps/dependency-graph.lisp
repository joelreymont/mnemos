(in-package #:hemis.deps)

;;;; Dependency Graph Module
;;;;
;;;; Analyzes import/export relationships between files to:
;;;; - Build dependency graphs
;;;; - Detect circular dependencies
;;;; - Identify coupling issues
;;;; - Find orphaned modules
;;;; - Calculate metrics (fan-in, fan-out, instability)
;;;; - Export visualizations (DOT, JSON)

;;; ===========================================================================
;;; Data Structures
;;; ===========================================================================

(defstruct dependency-node
  "Represents a file/module in the dependency graph."
  (id "" :type string)                ; Unique identifier
  (path "" :type string)              ; File path
  (language :unknown :type keyword)   ; Programming language
  (imports nil :type list)            ; List of import paths
  (exports nil :type list)            ; List of exported symbols
  (dependents nil :type list)         ; Nodes that depend on this
  (dependencies nil :type list))      ; Nodes this depends on

(defstruct dependency-edge
  "Represents a dependency relationship between two nodes."
  (from "" :type string)              ; Source node ID
  (to "" :type string)                ; Target node ID
  (type :import :type keyword)        ; :import, :require, :use
  (symbols nil :type list))           ; Specific symbols imported

(defstruct dependency-graph
  "Represents the complete dependency graph."
  (nodes nil :type list)              ; List of dependency-node
  (edges nil :type list)              ; List of dependency-edge
  (file-map (make-hash-table :test #'equal))) ; Path -> node mapping

;;; ===========================================================================
;;; Import/Export Extraction
;;; ===========================================================================

(defun extract-imports-lisp (file-path)
  "Extract imports from Common Lisp file."
  (let ((imports nil))
    (handler-case
        (with-open-file (stream file-path :direction :input)
          (loop for line = (read-line stream nil nil)
                while line
                do (progn
                     ;; (use-package :package-name)
                     (multiple-value-bind (match groups)
                         (scan-to-strings "\\(use-package\\s+[:#]([^\\s)]+)" line)
                       (when match
                         (push (aref groups 0) imports)))
                     ;; (:use #:package-name)
                     (multiple-value-bind (match groups)
                         (scan-to-strings "\\(:use\\s+#?:([^\\s)]+)" line)
                       (when match
                         (push (aref groups 0) imports)))
                     ;; (require :system-name)
                     (multiple-value-bind (match groups)
                         (scan-to-strings "\\(require\\s+[:#]([^\\s)]+)" line)
                       (when match
                         (push (aref groups 0) imports)))
                     ;; (asdf:load-system :system-name)
                     (multiple-value-bind (match groups)
                         (scan-to-strings "\\(asdf:load-system\\s+[:#]([^\\s)]+)" line)
                       (when match
                         (push (aref groups 0) imports))))))
      (error (e)
        (log-warning "deps" "Failed to extract Lisp imports from ~A: ~A" file-path e)))
    (remove-duplicates imports :test #'string-equal)))

(defun extract-imports-python (file-path)
  "Extract imports from Python file."
  (let ((imports nil))
    (handler-case
        (with-open-file (stream file-path :direction :input)
          (loop for line = (read-line stream nil nil)
                while line
                do (progn
                     ;; import module
                     (multiple-value-bind (match groups)
                         (scan-to-strings "^\\s*import\\s+([a-zA-Z_][a-zA-Z0-9_\\.]*)" line)
                       (when match
                         (push (aref groups 0) imports)))
                     ;; from module import ...
                     (multiple-value-bind (match groups)
                         (scan-to-strings "^\\s*from\\s+([a-zA-Z_][a-zA-Z0-9_\\.]*)" line)
                       (when match
                         (push (aref groups 0) imports))))))
      (error (e)
        (log-warning "deps" "Failed to extract Python imports from ~A: ~A" file-path e)))
    (remove-duplicates imports :test #'string-equal)))

(defun extract-imports-typescript (file-path)
  "Extract imports from TypeScript/JavaScript file."
  (let ((imports nil))
    (handler-case
        (with-open-file (stream file-path :direction :input)
          (loop for line = (read-line stream nil nil)
                while line
                do (progn
                     ;; import ... from 'module'
                     (multiple-value-bind (match groups)
                         (scan-to-strings "import\\s+.*?from\\s+['\"]([^'\"]+)['\"]" line)
                       (when match
                         (push (aref groups 0) imports)))
                     ;; import 'module'
                     (multiple-value-bind (match groups)
                         (scan-to-strings "import\\s+['\"]([^'\"]+)['\"]" line)
                       (when match
                         (push (aref groups 0) imports)))
                     ;; require('module')
                     (multiple-value-bind (match groups)
                         (scan-to-strings "require\\s*\\(['\"]([^'\"]+)['\"]\\)" line)
                       (when match
                         (push (aref groups 0) imports))))))
      (error (e)
        (log-warning "deps" "Failed to extract TS/JS imports from ~A: ~A" file-path e)))
    (remove-duplicates imports :test #'string-equal)))

(defun extract-imports (file-path language)
  "Extract imports from file based on language."
  (case language
    (:lisp (extract-imports-lisp file-path))
    (:python (extract-imports-python file-path))
    ((:typescript :javascript) (extract-imports-typescript file-path))
    (otherwise nil)))

(defun extract-exports-typescript (file-path)
  "Extract exports from TypeScript/JavaScript file."
  (let ((exports nil))
    (handler-case
        (with-open-file (stream file-path :direction :input)
          (loop for line = (read-line stream nil nil)
                while line
                do (progn
                     ;; export function name
                     (multiple-value-bind (match groups)
                         (scan-to-strings "export\\s+(?:async\\s+)?function\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)" line)
                       (when match
                         (push (aref groups 0) exports)))
                     ;; export class name
                     (multiple-value-bind (match groups)
                         (scan-to-strings "export\\s+class\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)" line)
                       (when match
                         (push (aref groups 0) exports)))
                     ;; export const name
                     (multiple-value-bind (match groups)
                         (scan-to-strings "export\\s+const\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)" line)
                       (when match
                         (push (aref groups 0) exports)))
                     ;; export interface name
                     (multiple-value-bind (match groups)
                         (scan-to-strings "export\\s+interface\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)" line)
                       (when match
                         (push (aref groups 0) exports)))
                     ;; export type name
                     (multiple-value-bind (match groups)
                         (scan-to-strings "export\\s+type\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)" line)
                       (when match
                         (push (aref groups 0) exports))))))
      (error (e)
        (log-warning "deps" "Failed to extract exports from ~A: ~A" file-path e)))
    (remove-duplicates exports :test #'string-equal)))

(defun extract-exports (file-path language)
  "Extract exports from file based on language."
  (case language
    ((:typescript :javascript) (extract-exports-typescript file-path))
    ;; Lisp and Python don't have explicit exports in the same way
    (otherwise nil)))

;;; ===========================================================================
;;; Graph Construction
;;; ===========================================================================

(defun make-node-id (file-path)
  "Generate unique node ID from file path."
  (namestring file-path))

(defun create-dependency-node (file-path language)
  "Create a dependency node for a file."
  (let* ((node-id (make-node-id file-path))
         (imports (extract-imports file-path language))
         (exports (extract-exports file-path language)))
    (make-dependency-node
     :id node-id
     :path (namestring file-path)
     :language language
     :imports imports
     :exports exports)))

(defun collect-source-files-for-deps (directory)
  "Collect source files for dependency analysis."
  (let ((files nil))
    (labels ((traverse (dir)
               (dolist (file (directory-files dir))
                 (let ((lang (hemis.stats:get-language-from-extension file)))
                   (when (member lang '(:lisp :python :typescript :javascript))
                     (push file files))))
               (dolist (subdir (subdirectories dir))
                 (let ((dir-name (car (last (pathname-directory subdir)))))
                   (unless (hemis.stats:is-excluded-directory-p dir-name)
                     (traverse subdir))))))
      (traverse (uiop:ensure-directory-pathname directory)))
    (nreverse files)))

(defun build-dependency-graph (&optional (root-path (getcwd)))
  "Build complete dependency graph for project."
  (log-info "deps" "Building dependency graph for ~A" root-path)
  (let* ((files (collect-source-files-for-deps root-path))
         (graph (make-dependency-graph))
         (file-map (graph-file-map graph))
         (nodes nil)
         (edges nil))

    ;; Create nodes for each file
    (dolist (file files)
      (let* ((lang (hemis.stats:get-language-from-extension file))
             (node (create-dependency-node file lang)))
        (push node nodes)
        (setf (gethash (node-id node) file-map) node)))

    ;; Create edges based on imports
    (dolist (node nodes)
      (dolist (import-path (node-imports node))
        ;; Try to resolve import to actual file
        (let ((target-node (resolve-import-to-node import-path file-map root-path)))
          (when target-node
            (let ((edge (make-dependency-edge
                        :from (node-id node)
                        :to (node-id target-node)
                        :type :import)))
              (push edge edges)
              ;; Update node dependencies
              (push (node-id target-node) (node-dependencies node))
              (push (node-id node) (node-dependents target-node)))))))

    (setf (graph-nodes graph) nodes)
    (setf (graph-edges graph) edges)
    (log-info "deps" "Graph built: ~D nodes, ~D edges"
             (length nodes) (length edges))
    graph))

(defun resolve-import-to-node (import-path file-map root-path)
  "Try to resolve an import path to an actual node."
  ;; This is a simplified resolver - would need more sophistication for real projects
  (or
   ;; Direct match by package name (Lisp)
   (gethash import-path file-map)
   ;; Try to find file with matching name
   (block found
     (maphash (lambda (id node)
                (declare (ignore id))
                (when (or (search import-path (node-path node))
                         (search import-path (pathname-name (node-path node))))
                  (return-from found node)))
              file-map)
     nil)))

;;; ===========================================================================
;;; Graph Analysis
;;; ===========================================================================

(defun find-circular-dependencies (graph)
  "Find circular dependencies in the graph using DFS."
  (let ((visited (make-hash-table :test #'equal))
        (rec-stack (make-hash-table :test #'equal))
        (cycles nil))

    (labels ((has-cycle-util (node-id path)
               (setf (gethash node-id visited) t)
               (setf (gethash node-id rec-stack) t)

               (let ((node (gethash node-id (graph-file-map graph))))
                 (when node
                   (dolist (dep-id (node-dependencies node))
                     (cond
                       ((not (gethash dep-id visited))
                        (when (has-cycle-util dep-id (cons node-id path))
                          (return-from has-cycle-util t)))
                       ((gethash dep-id rec-stack)
                        ;; Found cycle
                        (push (reverse (cons dep-id (cons node-id path))) cycles)
                        (return-from has-cycle-util t))))))

               (setf (gethash node-id rec-stack) nil)
               nil))

      ;; Check all nodes
      (dolist (node (graph-nodes graph))
        (unless (gethash (node-id node) visited)
          (has-cycle-util (node-id node) nil))))

    (remove-duplicates cycles :test #'equal)))

(defun find-orphaned-modules (graph)
  "Find modules with no dependencies and no dependents."
  (remove-if (lambda (node)
               (or (node-dependencies node)
                   (node-dependents node)))
             (graph-nodes graph)))

(defun find-hub-modules (graph &key (threshold 5))
  "Find modules with high fan-in (many dependents)."
  (remove-if (lambda (node)
               (< (length (node-dependents node)) threshold))
             (graph-nodes graph)))

(defun node-fan-in (node)
  "Calculate fan-in (number of incoming dependencies)."
  (length (node-dependents node)))

(defun node-fan-out (node)
  "Calculate fan-out (number of outgoing dependencies)."
  (length (node-dependencies node)))

(defun node-instability (node)
  "Calculate instability metric: fan-out / (fan-in + fan-out).
  0 = maximally stable, 1 = maximally unstable."
  (let ((fan-in (node-fan-in node))
        (fan-out (node-fan-out node))
        (total (+ (node-fan-in node) (node-fan-out node))))
    (if (zerop total)
        0.0
        (/ fan-out total 1.0))))

(defun calculate-coupling-score (node)
  "Calculate coupling score (total connections)."
  (+ (length (node-dependents node))
     (length (node-dependencies node))))

(defun graph-average-coupling (graph)
  "Calculate average coupling across all nodes."
  (let ((nodes (graph-nodes graph)))
    (if (zerop (length nodes))
        0.0
        (/ (reduce #'+ nodes :key #'calculate-coupling-score)
           (length nodes)
           1.0))))

(defun get-dependency-tree (graph node-id &optional (depth 0) (max-depth 10) (visited nil))
  "Get dependency tree for a node (what it depends on)."
  (when (or (>= depth max-depth)
            (member node-id visited :test #'string=))
    (return-from get-dependency-tree nil))

  (let* ((node (gethash node-id (graph-file-map graph)))
         (new-visited (cons node-id visited)))
    (when node
      (list :node node-id
            :depth depth
            :dependencies
            (mapcar (lambda (dep-id)
                     (get-dependency-tree graph dep-id (1+ depth) max-depth new-visited))
                   (node-dependencies node))))))

(defun get-reverse-dependency-tree (graph node-id &optional (depth 0) (max-depth 10) (visited nil))
  "Get reverse dependency tree (what depends on this node)."
  (when (or (>= depth max-depth)
            (member node-id visited :test #'string=))
    (return-from get-reverse-dependency-tree nil))

  (let* ((node (gethash node-id (graph-file-map graph)))
         (new-visited (cons node-id visited)))
    (when node
      (list :node node-id
            :depth depth
            :dependents
            (mapcar (lambda (dep-id)
                     (get-reverse-dependency-tree graph dep-id (1+ depth) max-depth new-visited))
                   (node-dependents node))))))

;;; ===========================================================================
;;; Visualization & Export
;;; ===========================================================================

(defun export-to-dot (graph &optional (stream t))
  "Export graph to DOT format for Graphviz."
  (format stream "digraph dependencies {~%")
  (format stream "  rankdir=LR;~%")
  (format stream "  node [shape=box];~%~%")

  ;; Nodes
  (dolist (node (graph-nodes graph))
    (format stream "  \"~A\" [label=\"~A\"];~%"
            (node-id node)
            (pathname-name (node-path node))))

  (format stream "~%")

  ;; Edges
  (dolist (edge (graph-edges graph))
    (format stream "  \"~A\" -> \"~A\";~%"
            (edge-from edge)
            (edge-to edge)))

  (format stream "}~%"))

(defun format-dependency-report (graph &optional (stream t))
  "Format dependency analysis report."
  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
  (format stream "Dependency Analysis Report~%")
  (format stream "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

  (let ((nodes (graph-nodes graph))
        (edges (graph-edges graph))
        (cycles (find-circular-dependencies graph))
        (orphans (find-orphaned-modules graph))
        (hubs (find-hub-modules graph)))

    ;; Overall stats
    (format stream "~%Overall:~%")
    (format stream "  Modules:           ~6D~%" (length nodes))
    (format stream "  Dependencies:      ~6D~%" (length edges))
    (format stream "  Avg Coupling:      ~6,2F~%~%" (graph-average-coupling graph))

    ;; Circular dependencies
    (format stream "Circular Dependencies: ~D~%" (length cycles))
    (when cycles
      (dolist (cycle cycles)
        (format stream "  ~{~A~^ -> ~}~%" cycle)))

    ;; Orphaned modules
    (format stream "~%Orphaned Modules: ~D~%" (length orphans))
    (when orphans
      (dolist (orphan (subseq orphans 0 (min 10 (length orphans))))
        (format stream "  ~A~%" (pathname-name (node-path orphan)))))

    ;; Hub modules
    (format stream "~%Hub Modules (high fan-in): ~D~%" (length hubs))
    (dolist (hub (subseq hubs 0 (min 10 (length hubs))))
      (format stream "  ~A (fan-in: ~D, fan-out: ~D, instability: ~,2F)~%"
              (pathname-name (node-path hub))
              (node-fan-in hub)
              (node-fan-out hub)
              (node-instability hub))))

  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%~%"))

(defun analyze-dependencies (&optional (root-path (getcwd)))
  "Main entry point: analyze and report on dependencies."
  (let ((graph (build-dependency-graph root-path)))
    (format-dependency-report graph)
    graph))

(defun generate-dependency-report (&optional (root-path (getcwd)) (output-file nil))
  "Generate and optionally save dependency report."
  (let ((graph (build-dependency-graph root-path)))
    (if output-file
        (with-open-file (stream output-file
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
          (format-dependency-report graph stream))
        (format-dependency-report graph))
    graph))
