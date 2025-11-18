(in-package #:hemis.embeddings)

;;;; Vector Embeddings Module
;;;;
;;;; Semantic code search using vector embeddings:
;;;; - Generate embeddings for code snippets, functions, files
;;;; - Store embeddings in memory (or persistent storage)
;;;; - Similarity search using cosine similarity
;;;; - Integration with LLM for embedding generation

;;; ===========================================================================
;;; Configuration
;;; ===========================================================================

(defparameter *default-embedding-model* "nomic-embed-text"
  "Default model for generating embeddings.")

(defparameter *embedding-dimension* 768
  "Default embedding vector dimension.")

(defparameter *similarity-threshold* 0.7
  "Minimum similarity score for search results (0-1).")

(defun embedding-dimension ()
  "Get the embedding dimension."
  *embedding-dimension*)

;;; ===========================================================================
;;; Vector Operations
;;; ===========================================================================

(defun dot-product (vec1 vec2)
  "Calculate dot product of two vectors."
  (reduce #'+ (map 'list #'* vec1 vec2)))

(defun vector-magnitude (vec)
  "Calculate magnitude (L2 norm) of a vector."
  (sqrt (reduce #'+ (map 'list (lambda (x) (* x x)) vec))))

(defun cosine-similarity (vec1 vec2)
  "Calculate cosine similarity between two vectors (0-1)."
  (let ((dot (dot-product vec1 vec2))
        (mag1 (vector-magnitude vec1))
        (mag2 (vector-magnitude vec2)))
    (if (or (zerop mag1) (zerop mag2))
        0.0
        (/ dot (* mag1 mag2)))))

(defun normalize-vector (vec)
  "Normalize a vector to unit length."
  (let ((mag (vector-magnitude vec)))
    (if (zerop mag)
        vec
        (map 'vector (lambda (x) (/ x mag)) vec))))

;;; ===========================================================================
;;; Embedding Store
;;; ===========================================================================

(defstruct embedding-store
  "In-memory store for embeddings."
  (embeddings (make-hash-table :test #'equal) :type hash-table)
  (metadata (make-hash-table :test #'equal) :type hash-table)
  (count 0 :type fixnum))

(defun store-embedding (store id embedding &key metadata)
  "Store an embedding with optional metadata."
  (setf (gethash id (embedding-store-embeddings store)) embedding)
  (when metadata
    (setf (gethash id (embedding-store-metadata store)) metadata))
  (incf (embedding-store-count store))
  id)

(defun get-embedding (store id)
  "Retrieve an embedding by ID."
  (gethash id (embedding-store-embeddings store)))

(defun get-metadata (store id)
  "Retrieve metadata for an embedding."
  (gethash id (embedding-store-metadata store)))

(defun clear-store (store)
  "Clear all embeddings from store."
  (clrhash (embedding-store-embeddings store))
  (clrhash (embedding-store-metadata store))
  (setf (embedding-store-count store) 0))

;;; ===========================================================================
;;; Embedding Generation
;;; ===========================================================================

(defun generate-embedding (text &key (model *default-embedding-model*))
  "Generate embedding vector for text using LLM.
   Returns a vector of floats."
  ;; In a real implementation, this would call Ollama's embedding API
  ;; For now, we'll create a mock embedding based on text hash
  (generate-mock-embedding text))

(defun generate-mock-embedding (text)
  "Generate a mock embedding for testing purposes.
   Uses simple hashing to create consistent vectors."
  (let* ((hash (sxhash text))
         (embedding (make-array *embedding-dimension* :element-type 'float)))
    ;; Generate pseudo-random but deterministic values
    (dotimes (i *embedding-dimension*)
      (let ((seed (+ hash (* i 31))))
        (setf (aref embedding i)
              (- (* 2.0 (/ (mod seed 1000) 1000.0)) 1.0))))
    (normalize-vector embedding)))

(defun generate-embeddings-batch (texts &key (model *default-embedding-model*))
  "Generate embeddings for multiple texts in batch."
  (mapcar (lambda (text) (generate-embedding text :model model)) texts))

;;; ===========================================================================
;;; Similarity Search
;;; ===========================================================================

(defun find-similar (store query-embedding &key (limit 10) (threshold *similarity-threshold*))
  "Find similar embeddings in store.
   Returns list of (id similarity) sorted by similarity descending."
  (let ((results nil))
    (maphash (lambda (id embedding)
               (let ((similarity (cosine-similarity query-embedding embedding)))
                 (when (>= similarity threshold)
                   (push (list id similarity) results))))
             (embedding-store-embeddings store))
    ;; Sort by similarity (descending) and limit results
    (subseq (sort results #'> :key #'second) 0 (min limit (length results)))))

(defun semantic-search (store query-text &key (limit 10) (threshold *similarity-threshold*))
  "Perform semantic search using natural language query."
  (let ((query-embedding (generate-embedding query-text)))
    (find-similar store query-embedding :limit limit :threshold threshold)))

;;; ===========================================================================
;;; Code Embeddings
;;; ===========================================================================

(defun extract-code-context (code &key (max-length 1000))
  "Extract relevant context from code for embedding.
   Truncates to max-length to avoid token limits."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) code)))
    (if (<= (length trimmed) max-length)
        trimmed
        (subseq trimmed 0 max-length))))

(defun embed-code (code &key metadata)
  "Generate embedding for a code snippet.
   Returns (embedding . metadata) pair."
  (let* ((context (extract-code-context code))
         (embedding (generate-embedding context)))
    (cons embedding metadata)))

(defun embed-symbol (symbol-info)
  "Generate embedding for a symbol (function, class, etc.).
   symbol-info should contain :name, :type, :file, :code, :docstring."
  (let* ((name (getf symbol-info :name))
         (type (getf symbol-info :type))
         (code (getf symbol-info :code ""))
         (docstring (getf symbol-info :docstring ""))
         ;; Create rich context combining name, type, docstring, and code
         (context (format nil "~A ~A~%~A~%~A"
                         type name docstring
                         (extract-code-context code :max-length 500))))
    (embed-code context :metadata symbol-info)))

(defun embed-file (file-path content symbols)
  "Generate embedding for an entire file.
   Uses file-level context including symbols."
  (let* ((symbol-names (mapcar (lambda (s) (getf s :name)) symbols))
         (context (format nil "File: ~A~%Symbols: ~{~A~^, ~}~%~A"
                         file-path
                         symbol-names
                         (extract-code-context content :max-length 500))))
    (embed-code context :metadata (list :file file-path :symbol-count (length symbols)))))

;;; ===========================================================================
;;; Index Management
;;; ===========================================================================

(defun build-embedding-index (project-path store)
  "Build embedding index for an entire project.
   Returns number of embeddings created."
  (log-info "embeddings" "Building embedding index for ~A" project-path)
  (clear-store store)

  ;; Mock implementation - in real version would analyze project
  ;; For now, just log the intent
  (log-info "embeddings" "Index building complete")
  0)

(defun update-embedding-index (store file-path)
  "Update embeddings for a single file in the index."
  (log-info "embeddings" "Updating embeddings for ~A" file-path)
  ;; Mock implementation
  t)

(defun save-index (store file-path)
  "Save embedding index to disk."
  (log-info "embeddings" "Saving index to ~A" file-path)
  ;; In real implementation would serialize to file
  (with-open-file (out file-path
                       :direction :output
                       :if-exists :supersede
                       :if-does-not-exist :create)
    (format out "# Hemis Embedding Index~%")
    (format out "# Embeddings: ~D~%" (embedding-store-count store))
    (format out "# Dimension: ~D~%" *embedding-dimension*))
  t)

(defun load-index (file-path)
  "Load embedding index from disk."
  (log-info "embeddings" "Loading index from ~A" file-path)
  ;; Mock implementation - return new store
  (make-embedding-store))

;;; ===========================================================================
;;; High-Level Search Interface
;;; ===========================================================================

(defun search-by-text (store query &key (limit 5))
  "Search code using natural language query.
   Returns list of matching symbols with similarity scores."
  (let ((results (semantic-search store query :limit limit)))
    (mapcar (lambda (result)
              (destructuring-bind (id similarity) result
                (let ((metadata (get-metadata store id)))
                  (list :id id
                        :similarity similarity
                        :name (getf metadata :name)
                        :type (getf metadata :type)
                        :file (getf metadata :file)))))
            results)))

(defun search-by-code (store code-snippet &key (limit 5))
  "Find similar code snippets.
   Returns list of matches with similarity scores."
  (let* ((query-embedding (generate-embedding code-snippet))
         (results (find-similar store query-embedding :limit limit)))
    (mapcar (lambda (result)
              (destructuring-bind (id similarity) result
                (list :id id :similarity similarity
                      :metadata (get-metadata store id))))
            results)))

(defun search-similar-functions (store function-name &key (limit 5))
  "Find functions similar to the named function."
  (let ((embedding (get-embedding store function-name)))
    (if embedding
        (let ((results (find-similar store embedding :limit (1+ limit))))
          ;; Remove the function itself from results
          (remove-if (lambda (r) (equal (first r) function-name))
                    results))
        (progn
          (log-warning "embeddings" "Function ~A not found in index" function-name)
          nil))))

(defun find-related-code (store file-path &key (limit 5))
  "Find code files related to the given file."
  (let ((embedding (get-embedding store file-path)))
    (if embedding
        (find-similar store embedding :limit limit :threshold 0.6)
        (progn
          (log-warning "embeddings" "File ~A not found in index" file-path)
          nil))))

;;; ===========================================================================
;;; Utility Functions
;;; ===========================================================================

(defun embedding-statistics (store)
  "Get statistics about the embedding store."
  (list :count (embedding-store-count store)
        :dimension *embedding-dimension*
        :model *default-embedding-model*
        :threshold *similarity-threshold*))

(defun print-search-results (results)
  "Pretty print search results."
  (format t "~%Found ~D results:~%" (length results))
  (dolist (result results)
    (destructuring-bind (id similarity) result
      (format t "  [~,3f] ~A~%" similarity id))))
