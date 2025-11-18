;;;; code-tools.lisp
;;;; Code-related tools for Hemis

(in-package :hemis.tools)

;;; ----------------------------------------------------------------------------
;;; Find Definition Tool
;;; ----------------------------------------------------------------------------

(deftool "find-definition" (args)
  "Find the definition of a symbol."
  '(:type "object"
    :properties (("symbol" . (:type "string"
                              :description "Symbol name to find")))
    :required ("symbol"))
  (let* ((symbol-name (getf args :symbol))
         (location (find-definition symbol-name)))
    (if location
        (list :symbol symbol-name
              :location (list :file (slot-value location 'hemis.core::file-path)
                              :range (slot-value location 'hemis.core::range)))
        (list :symbol symbol-name
              :found nil))))

;;; ----------------------------------------------------------------------------
;;; Find Usages Tool
;;; ----------------------------------------------------------------------------

(deftool "find-usages" (args)
  "Find all usages of a symbol."
  '(:type "object"
    :properties (("symbol" . (:type "string"
                              :description "Symbol name to find usages of")))
    :required ("symbol"))
  (let* ((symbol-name (getf args :symbol))
         (usages (find-usages symbol-name)))
    (list :symbol symbol-name
          :count (length usages)
          :usages (mapcar (lambda (ref)
                            (let ((loc (slot-value ref 'hemis.core::location)))
                              (list :file (slot-value loc 'hemis.core::file-path)
                                    :kind (slot-value ref 'hemis.core::kind))))
                          usages))))

;;; ----------------------------------------------------------------------------
;;; List Symbols Tool
;;; ----------------------------------------------------------------------------

(deftool "list-symbols" (args)
  "List all symbols in the current project."
  '(:type "object"
    :properties (("kind" . (:type "string"
                            :description "Optional: filter by kind (function, variable, etc.)")))
    :required ())
  (let* ((kind-str (getf args :kind))
         (kind (when kind-str (intern (string-upcase kind-str) :keyword)))
         (symbols (if kind
                      (hemis.index:symbols-by-kind kind)
                      (all-symbols))))
    (list :count (length symbols)
          :symbols (mapcar (lambda (sym)
                             (list :name (slot-value sym 'hemis.core::name)
                                   :kind (slot-value sym 'hemis.core::kind)))
                           symbols))))

;;; ----------------------------------------------------------------------------
;;; Symbol Info Tool
;;; ----------------------------------------------------------------------------

(deftool "symbol-info" (args)
  "Get detailed information about a symbol."
  '(:type "object"
    :properties (("symbol" . (:type "string"
                              :description "Symbol name")))
    :required ("symbol"))
  (let* ((symbol-name (getf args :symbol))
         (symbol-info (lookup-symbol symbol-name)))
    (if symbol-info
        (list :name (slot-value symbol-info 'hemis.core::name)
              :kind (slot-value symbol-info 'hemis.core::kind)
              :docstring (slot-value symbol-info 'hemis.core::docstring)
              :signature (slot-value symbol-info 'hemis.core::signature)
              :location (let ((loc (slot-value symbol-info 'hemis.core::location)))
                          (when loc
                            (list :file (slot-value loc 'hemis.core::file-path)))))
        (list :symbol symbol-name
              :found nil))))
