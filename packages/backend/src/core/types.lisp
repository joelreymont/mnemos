;;;; types.lisp
;;;; Core type definitions for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Basic Types
;;; ----------------------------------------------------------------------------

(deftype project-id ()
  "Unique identifier for a project."
  'string)

(deftype file-path ()
  "File system path (relative or absolute)."
  'string)

(deftype line-number ()
  "Line number in a file (1-indexed)."
  '(integer 1 *))

(deftype column-number ()
  "Column number in a line (0-indexed)."
  '(integer 0 *))

;;; ----------------------------------------------------------------------------
;;; Position and Range Structures
;;; ----------------------------------------------------------------------------

(defstruct (source-position (:constructor make-source-position (line column))
                            (:conc-name pos-))
  "Represents a position in a text file."
  (line 1 :type line-number)
  (column 0 :type column-number))

(defstruct (source-range (:constructor make-source-range (start end))
                         (:conc-name range-))
  "Represents a range in a text file."
  (start (make-source-position 1 0) :type source-position)
  (end   (make-source-position 1 0) :type source-position))

(defstruct (location (:constructor make-location (file-path &optional range))
                     (:conc-name loc-))
  "Represents a location in a file."
  (file-path "" :type file-path)
  (range nil :type (or null source-range)))

;;; ----------------------------------------------------------------------------
;;; Symbol and Reference Types
;;; ----------------------------------------------------------------------------

(defstruct symbol-info
  "Information about a symbol (function, variable, class, etc.)."
  (name "" :type string)
  (kind :unknown :type keyword)  ; :function, :variable, :class, :method, etc.
  (location nil :type (or null location))
  (docstring nil :type (or null string))
  (signature nil :type (or null string))
  (metadata nil :type list))  ; Plist for additional metadata

(defstruct reference
  "A reference to a symbol."
  (symbol-name "" :type string)
  (location nil :type (or null location))
  (kind :usage :type keyword))  ; :definition, :usage, :import, etc.

;;; ----------------------------------------------------------------------------
;;; Project and Index Types
;;; ----------------------------------------------------------------------------

(defstruct project
  "Represents a project being indexed."
  (id "" :type project-id)
  (name "" :type string)
  (root-path "" :type file-path)
  (config nil :type (or null hash-table))
  (indexed-files nil :type list)
  (last-indexed nil :type (or null integer))
  (metadata nil :type list))

(defstruct file-info
  "Information about an indexed file."
  (path "" :type file-path)
  (language :unknown :type keyword)
  (size 0 :type integer)
  (modified 0 :type integer)
  (checksum nil :type (or null string))
  (symbols nil :type list))  ; List of symbol-info

;;; ----------------------------------------------------------------------------
;;; Note Types
;;; ----------------------------------------------------------------------------

(defstruct note
  "A note attached to a code location."
  (id "" :type string)
  (content "" :type string)
  (location nil :type (or null location))
  (tags nil :type list)
  (backlinks nil :type list)
  (created 0 :type integer)
  (modified 0 :type integer))

;;; ----------------------------------------------------------------------------
;;; Helper Functions
;;; ----------------------------------------------------------------------------

(defun source-position= (p1 p2)
  "Check if two positions are equal."
  (and (= (pos-line p1) (pos-line p2))
       (= (pos-column p1) (pos-column p2))))

(defun source-position< (p1 p2)
  "Check if p1 comes before p2."
  (or (< (pos-line p1) (pos-line p2))
      (and (= (pos-line p1) (pos-line p2))
           (< (pos-column p1) (pos-column p2)))))

(defun range-contains-position (range position)
  "Check if a range contains a position."
  (and (not (source-position< position (range-start range)))
       (source-position< position (range-end range))))

(defun range-overlaps (r1 r2)
  "Check if two ranges overlap."
  (not (or (source-position< (range-end r1) (range-start r2))
           (source-position< (range-end r2) (range-start r1)))))
