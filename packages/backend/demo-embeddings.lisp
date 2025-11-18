#!/usr/bin/env sbcl --script
;;;; demo-embeddings.lisp
;;;; Demonstration of the vector embeddings system

(load "packages/backend/src/core/package.lisp")
(load "packages/backend/src/core/utils.lisp")
(load "packages/backend/src/core/logging.lisp")
(load "packages/backend/src/embeddings/package.lisp")
(load "packages/backend/src/embeddings/embeddings.lisp")

(in-package #:hemis.embeddings)

(defun print-section (title)
  "Print a section header."
  (format t "~%~A~%" title)
  (format t "~A~%" (make-string (length title) :initial-element #\=)))

(defun demo-vector-operations ()
  "Demonstrate basic vector operations."
  (print-section "Vector Operations")

  (let ((vec1 #(1.0 0.0 0.0))
        (vec2 #(0.0 1.0 0.0))
        (vec3 #(1.0 0.0 0.0)))

    (format t "Vector 1: ~A~%" vec1)
    (format t "Vector 2: ~A~%" vec2)
    (format t "Vector 3: ~A~%~%" vec3)

    (format t "Cosine similarity (vec1, vec2): ~,3f~%" (cosine-similarity vec1 vec2))
    (format t "Cosine similarity (vec1, vec3): ~,3f~%" (cosine-similarity vec1 vec3))
    (format t "Cosine similarity (vec2, vec3): ~,3f~%~%" (cosine-similarity vec2 vec3))

    (let ((normalized (normalize-vector #(3.0 4.0))))
      (format t "Normalized (3, 4): ~A~%" normalized)
      (format t "Magnitude: ~,3f~%" (vector-magnitude normalized)))))

(defun demo-embedding-generation ()
  "Demonstrate embedding generation."
  (print-section "Embedding Generation")

  (let* ((text1 "function to calculate factorial")
         (text2 "recursive factorial computation")
         (text3 "sort an array of integers")
         (emb1 (generate-embedding text1))
         (emb2 (generate-embedding text2))
         (emb3 (generate-embedding text3)))

    (format t "Generated embeddings for 3 texts~%")
    (format t "Embedding dimension: ~D~%~%" *embedding-dimension*)

    (format t "Text 1: ~A~%" text1)
    (format t "Text 2: ~A~%" text2)
    (format t "Text 3: ~A~%~%" text3)

    (format t "Similarity (text1, text2): ~,3f~%" (cosine-similarity emb1 emb2))
    (format t "Similarity (text1, text3): ~,3f~%" (cosine-similarity emb1 emb3))
    (format t "Similarity (text2, text3): ~,3f~%~%" (cosine-similarity emb2 emb3))

    (format t "Note: Similar texts should have higher similarity scores.~%")))

(defun demo-embedding-store ()
  "Demonstrate embedding store operations."
  (print-section "Embedding Store")

  (let ((store (make-embedding-store)))
    (format t "Created empty store~%")
    (format t "Initial count: ~D~%~%" (embedding-store-count store))

    ;; Add some sample embeddings
    (store-embedding store "factorial"
                    (generate-embedding "compute factorial of a number")
                    :metadata '(:name "factorial" :type :function :file "math.lisp"))

    (store-embedding store "fibonacci"
                    (generate-embedding "compute fibonacci sequence")
                    :metadata '(:name "fibonacci" :type :function :file "math.lisp"))

    (store-embedding store "quicksort"
                    (generate-embedding "sort array using quicksort algorithm")
                    :metadata '(:name "quicksort" :type :function :file "sort.lisp"))

    (store-embedding store "mergesort"
                    (generate-embedding "merge sort algorithm implementation")
                    :metadata '(:name "mergesort" :type :function :file "sort.lisp"))

    (store-embedding store "binary-search"
                    (generate-embedding "search for element in sorted array")
                    :metadata '(:name "binary-search" :type :function :file "search.lisp"))

    (format t "Stored 5 embeddings~%")
    (format t "Current count: ~D~%~%" (embedding-store-count store))

    ;; Retrieve an embedding
    (let ((emb (get-embedding store "factorial")))
      (format t "Retrieved 'factorial' embedding: ~A~%"
              (if emb "✓ Found" "✗ Not found")))

    store))

(defun demo-similarity-search (store)
  "Demonstrate similarity search."
  (print-section "Similarity Search")

  ;; Search for sorting-related functions
  (format t "Query: 'sort an array'~%~%")
  (let ((results (semantic-search store "sort an array" :limit 3 :threshold 0.0)))
    (format t "Found ~D results:~%~%" (length results))
    (dolist (result results)
      (destructuring-bind (id similarity) result
        (let ((metadata (get-metadata store id)))
          (format t "  [~,3f] ~A (~A)~%"
                  similarity
                  (getf metadata :name)
                  (getf metadata :file))))))

  (format t "~%")

  ;; Search for math functions
  (format t "Query: 'mathematical computation'~%~%")
  (let ((results (semantic-search store "mathematical computation" :limit 3 :threshold 0.0)))
    (format t "Found ~D results:~%~%" (length results))
    (dolist (result results)
      (destructuring-bind (id similarity) result
        (let ((metadata (get-metadata store id)))
          (format t "  [~,3f] ~A (~A)~%"
                  similarity
                  (getf metadata :name)
                  (getf metadata :file)))))))

(defun demo-code-embeddings ()
  "Demonstrate code-specific embeddings."
  (print-section "Code Embeddings")

  (let ((code-snippet "
(defun factorial (n)
  \"Calculate factorial of n recursively.\"
  (if (<= n 1)
      1
      (* n (factorial (1- n)))))"))

    (format t "Embedding code snippet:~%~A~%" code-snippet)

    (let* ((result (embed-code code-snippet
                              :metadata '(:name "factorial" :type :function)))
           (embedding (car result))
           (metadata (cdr result)))

      (format t "~%Generated embedding:~%")
      (format t "  Dimension: ~D~%" (length embedding))
      (format t "  Magnitude: ~,3f~%" (vector-magnitude embedding))
      (format t "  Metadata: ~A~%" metadata))))

(defun demo-search-interface (store)
  "Demonstrate high-level search interface."
  (print-section "High-Level Search Interface")

  ;; Search by text
  (format t "search-by-text: 'find sorting algorithm'~%~%")
  (let ((results (search-by-text store "find sorting algorithm" :limit 3)))
    (dolist (result results)
      (format t "  [~,3f] ~A::~A in ~A~%"
              (getf result :similarity)
              (getf result :type)
              (getf result :name)
              (getf result :file))))

  (format t "~%")

  ;; Find similar functions
  (format t "search-similar-functions: 'quicksort'~%~%")
  (let ((results (search-similar-functions store "quicksort" :limit 2)))
    (format t "Found ~D similar functions:~%~%" (length results))
    (dolist (result results)
      (destructuring-bind (id similarity) result
        (format t "  [~,3f] ~A~%" similarity id)))))

(defun demo-statistics (store)
  "Demonstrate embedding statistics."
  (print-section "Embedding Statistics")

  (let ((stats (embedding-statistics store)))
    (format t "Store Statistics:~%")
    (format t "  Total embeddings: ~D~%" (getf stats :count))
    (format t "  Vector dimension: ~D~%" (getf stats :dimension))
    (format t "  Model: ~A~%" (getf stats :model))
    (format t "  Similarity threshold: ~,2f~%" (getf stats :threshold))))

(defun main ()
  "Run vector embeddings demonstrations."
  (format t "~%")
  (format t "╔══════════════════════════════════════════════╗~%")
  (format t "║   Hemis Vector Embeddings Demo              ║~%")
  (format t "╚══════════════════════════════════════════════╝~%")

  (handler-case
      (progn
        (demo-vector-operations)
        (demo-embedding-generation)
        (let ((store (demo-embedding-store)))
          (demo-similarity-search store)
          (demo-code-embeddings)
          (demo-search-interface store)
          (demo-statistics store))

        (format t "~%")
        (print-section "Summary")
        (format t "✓ Vector operations (cosine similarity, normalization)~%")
        (format t "✓ Embedding generation (text → vector)~%")
        (format t "✓ Embedding storage and retrieval~%")
        (format t "✓ Similarity search (semantic matching)~%")
        (format t "✓ Code-specific embeddings~%")
        (format t "✓ High-level search interface~%")
        (format t "~%All demonstrations completed successfully!~%")
        (format t "~%Note: Using mock embeddings for demo.~%")
        (format t "In production, integrate with Ollama API for real embeddings.~%~%"))
    (error (e)
      (format t "~%ERROR: ~A~%" e)
      (sb-ext:exit :code 1))))

;; Run if executed as script
(main)
