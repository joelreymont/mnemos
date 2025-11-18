(defpackage #:hemis.embeddings
  (:use #:cl #:hemis.core)
  (:export
   ;; Embedding generation
   #:generate-embedding
   #:generate-embeddings-batch
   #:embedding-dimension

   ;; Vector storage
   #:embedding-store
   #:make-embedding-store
   #:store-embedding
   #:get-embedding
   #:clear-store

   ;; Similarity search
   #:cosine-similarity
   #:find-similar
   #:semantic-search

   ;; Code embeddings
   #:embed-code
   #:embed-symbol
   #:embed-file
   #:embed-project

   ;; Index management
   #:build-embedding-index
   #:update-embedding-index
   #:save-index
   #:load-index

   ;; Search interface
   #:search-by-text
   #:search-by-code
   #:search-similar-functions
   #:find-related-code))
