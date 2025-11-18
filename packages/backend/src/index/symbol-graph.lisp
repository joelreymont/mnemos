;;;; symbol-graph.lisp
;;;; Symbol graph management for Hemis

(in-package :hemis.index)

;;; ----------------------------------------------------------------------------
;;; Symbol Storage
;;; ----------------------------------------------------------------------------

(defparameter *symbol-table* (make-string-hash-table 1000)
  "Global symbol table mapping symbol names to symbol-info structures.")

(defparameter *references-table* (make-string-hash-table 1000)
  "Table mapping symbol names to lists of references.")

;;; ----------------------------------------------------------------------------
;;; Symbol Operations
;;; ----------------------------------------------------------------------------

(defun add-symbol (symbol-info)
  "Add a symbol to the symbol graph."
  (let ((name (slot-value symbol-info 'hemis.core::name)))
    (setf (gethash name *symbol-table*) symbol-info)
    (log-info "Added symbol: ~A (~A)" name (slot-value symbol-info 'hemis.core::kind))))

(defun lookup-symbol (name)
  "Find a symbol by name."
  (gethash name *symbol-table*))

(defun remove-symbol (name)
  "Remove a symbol from the graph."
  (remhash name *symbol-table*)
  (remhash name *references-table*))

;;; ----------------------------------------------------------------------------
;;; Reference Operations
;;; ----------------------------------------------------------------------------

(defun add-reference (reference)
  "Add a reference to a symbol."
  (let ((symbol-name (slot-value reference 'hemis.core::symbol-name)))
    (push reference (gethash symbol-name *references-table*))))

(defun find-usages (symbol-name)
  "Find all usages of a symbol."
  (gethash symbol-name *references-table*))

(defun find-definition (symbol-name)
  "Find the definition of a symbol."
  (let ((symbol-info (lookup-symbol symbol-name)))
    (when symbol-info
      (slot-value symbol-info 'hemis.core::location))))

;;; ----------------------------------------------------------------------------
;;; Graph Queries
;;; ----------------------------------------------------------------------------

(defun all-symbols ()
  "Get all symbols in the graph."
  (loop for symbol being the hash-values of *symbol-table*
        collect symbol))

(defun symbols-by-kind (kind)
  "Get all symbols of a specific kind (:function, :variable, etc.)."
  (loop for symbol being the hash-values of *symbol-table*
        when (eq (slot-value symbol 'hemis.core::kind) kind)
        collect symbol))

(defun clear-symbol-graph ()
  "Clear the entire symbol graph."
  (clrhash *symbol-table*)
  (clrhash *references-table*)
  (log-info "Cleared symbol graph"))
