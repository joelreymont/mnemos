(defpackage #:hemis-v2.cache.lru
  (:use #:cl)
  (:export
   ;; Cache class
   #:lru-cache
   #:make-lru-cache

   ;; Cache operations
   #:cache-get
   #:cache-put
   #:cache-remove
   #:cache-clear
   #:cache-contains-p

   ;; Cache statistics
   #:cache-size
   #:cache-capacity
   #:cache-hit-count
   #:cache-miss-count
   #:cache-hit-rate

   ;; Cache management
   #:cache-keys
   #:cache-values
   #:cache-entries))

(in-package #:hemis-v2.cache.lru)

;;; LRU Cache Node

(defclass cache-node ()
  ((key :initarg :key :accessor node-key)
   (value :initarg :value :accessor node-value)
   (prev :initform nil :accessor node-prev)
   (next :initform nil :accessor node-next)
   (access-count :initform 0 :accessor node-access-count)
   (last-access :initform (get-universal-time) :accessor node-last-access))
  (:documentation "Node in the LRU cache doubly-linked list"))

(defmethod print-object ((node cache-node) stream)
  (print-unreadable-object (node stream :type t)
    (format stream "~S => ~S (accessed ~D times)"
            (node-key node) (node-value node) (node-access-count node))))

;;; LRU Cache

(defclass lru-cache ()
  ((capacity :initarg :capacity
             :accessor cache-capacity
             :initform 1000
             :documentation "Maximum number of entries in the cache")
   (hash-table :initform (make-hash-table :test 'equal)
               :accessor cache-hash-table
               :documentation "Hash table for O(1) lookup")
   (head :initform nil
         :accessor cache-head
         :documentation "Head of doubly-linked list (most recently used)")
   (tail :initform nil
         :accessor cache-tail
         :documentation "Tail of doubly-linked list (least recently used)")
   (size :initform 0
         :accessor cache-size
         :documentation "Current number of entries")
   (hit-count :initform 0
              :accessor cache-hit-count
              :documentation "Number of cache hits")
   (miss-count :initform 0
               :accessor cache-miss-count
               :documentation "Number of cache misses")
   (eviction-count :initform 0
                   :accessor cache-eviction-count
                   :documentation "Number of evictions")
   (lock :initform (bt:make-lock "lru-cache-lock")
         :accessor cache-lock
         :documentation "Lock for thread-safe operations"))
  (:documentation "Thread-safe LRU (Least Recently Used) cache implementation"))

(defun make-lru-cache (&key (capacity 1000))
  "Create a new LRU cache with the specified capacity"
  (make-instance 'lru-cache :capacity capacity))

;;; Doubly-Linked List Operations

(defun remove-node (cache node)
  "Remove a node from the doubly-linked list"
  (let ((prev (node-prev node))
        (next (node-next node)))
    (when prev
      (setf (node-next prev) next))
    (when next
      (setf (node-prev next) prev))
    (when (eq node (cache-head cache))
      (setf (cache-head cache) next))
    (when (eq node (cache-tail cache))
      (setf (cache-tail cache) prev))))

(defun add-to-head (cache node)
  "Add a node to the head of the list (most recently used)"
  (let ((old-head (cache-head cache)))
    (setf (node-prev node) nil
          (node-next node) old-head)
    (when old-head
      (setf (node-prev old-head) node))
    (setf (cache-head cache) node)
    (unless (cache-tail cache)
      (setf (cache-tail cache) node))))

(defun move-to-head (cache node)
  "Move an existing node to the head (mark as most recently used)"
  (unless (eq node (cache-head cache))
    (remove-node cache node)
    (add-to-head cache node)))

(defun remove-tail (cache)
  "Remove and return the tail node (least recently used)"
  (let ((tail (cache-tail cache)))
    (when tail
      (remove-node cache tail)
      (remhash (node-key tail) (cache-hash-table cache))
      (decf (cache-size cache))
      (incf (cache-eviction-count cache))
      tail)))

;;; Cache Operations

(defun cache-get (cache key &optional default)
  "Get a value from the cache. Returns (values value found-p).
   If key is not found, returns default and nil."
  (bt:with-lock-held ((cache-lock cache))
    (let ((node (gethash key (cache-hash-table cache))))
      (if node
          (progn
            ;; Update access statistics
            (incf (cache-hit-count cache))
            (incf (node-access-count node))
            (setf (node-last-access node) (get-universal-time))
            ;; Move to head (mark as recently used)
            (move-to-head cache node)
            (values (node-value node) t))
          (progn
            (incf (cache-miss-count cache))
            (values default nil))))))

(defun cache-put (cache key value)
  "Put a key-value pair into the cache"
  (bt:with-lock-held ((cache-lock cache))
    (let ((node (gethash key (cache-hash-table cache))))
      (if node
          ;; Update existing node
          (progn
            (setf (node-value node) value)
            (incf (node-access-count node))
            (setf (node-last-access node) (get-universal-time))
            (move-to-head cache node))
          ;; Add new node
          (progn
            (let ((new-node (make-instance 'cache-node :key key :value value)))
              ;; Check capacity and evict if necessary
              (when (>= (cache-size cache) (cache-capacity cache))
                (remove-tail cache))
              ;; Add new node
              (setf (gethash key (cache-hash-table cache)) new-node)
              (add-to-head cache new-node)
              (incf (cache-size cache))))))
    value))

(defun cache-remove (cache key)
  "Remove a key from the cache. Returns t if key was found, nil otherwise."
  (bt:with-lock-held ((cache-lock cache))
    (let ((node (gethash key (cache-hash-table cache))))
      (when node
        (remove-node cache node)
        (remhash key (cache-hash-table cache))
        (decf (cache-size cache))
        t))))

(defun cache-clear (cache)
  "Remove all entries from the cache"
  (bt:with-lock-held ((cache-lock cache))
    (clrhash (cache-hash-table cache))
    (setf (cache-head cache) nil
          (cache-tail cache) nil
          (cache-size cache) 0
          (cache-hit-count cache) 0
          (cache-miss-count cache) 0
          (cache-eviction-count cache) 0)))

(defun cache-contains-p (cache key)
  "Check if a key exists in the cache"
  (bt:with-lock-held ((cache-lock cache))
    (not (null (gethash key (cache-hash-table cache))))))

;;; Cache Statistics

(defun cache-hit-rate (cache)
  "Calculate cache hit rate (0.0 to 1.0)"
  (let ((total (+ (cache-hit-count cache) (cache-miss-count cache))))
    (if (zerop total)
        0.0
        (/ (cache-hit-count cache) total 1.0))))

(defun cache-stats (cache)
  "Get cache statistics as a property list"
  (bt:with-lock-held ((cache-lock cache))
    (list :size (cache-size cache)
          :capacity (cache-capacity cache)
          :hit-count (cache-hit-count cache)
          :miss-count (cache-miss-count cache)
          :eviction-count (cache-eviction-count cache)
          :hit-rate (cache-hit-rate cache))))

;;; Cache Inspection

(defun cache-keys (cache)
  "Return a list of all keys in the cache (in no particular order)"
  (bt:with-lock-held ((cache-lock cache))
    (loop for key being the hash-keys of (cache-hash-table cache)
          collect key)))

(defun cache-values (cache)
  "Return a list of all values in the cache (in no particular order)"
  (bt:with-lock-held ((cache-lock cache))
    (loop for node being the hash-values of (cache-hash-table cache)
          collect (node-value node))))

(defun cache-entries (cache)
  "Return a list of (key . value) pairs for all entries"
  (bt:with-lock-held ((cache-lock cache))
    (loop for node being the hash-values of (cache-hash-table cache)
          collect (cons (node-key node) (node-value node)))))

(defun cache-entries-by-access (cache)
  "Return entries sorted by access frequency (most accessed first)"
  (bt:with-lock-held ((cache-lock cache))
    (let ((nodes (loop for node being the hash-values of (cache-hash-table cache)
                       collect node)))
      (sort nodes #'> :key #'node-access-count)
      (mapcar (lambda (node)
                (list :key (node-key node)
                      :value (node-value node)
                      :access-count (node-access-count node)
                      :last-access (node-last-access node)))
              nodes))))

(defmethod print-object ((cache lru-cache) stream)
  (print-unreadable-object (cache stream :type t)
    (format stream "size: ~D/~D, hit-rate: ~,2F"
            (cache-size cache)
            (cache-capacity cache)
            (cache-hit-rate cache))))

;;; Example usage:
;;;
;;; ;; Create a cache with capacity 100
;;; (defvar *cache* (make-lru-cache :capacity 100))
;;;
;;; ;; Put values
;;; (cache-put *cache* "key1" "value1")
;;; (cache-put *cache* "key2" "value2")
;;;
;;; ;; Get values
;;; (cache-get *cache* "key1")  ; => "value1", T
;;; (cache-get *cache* "key3")  ; => NIL, NIL
;;;
;;; ;; Check statistics
;;; (cache-stats *cache*)
;;; ; => (:SIZE 2 :CAPACITY 100 :HIT-COUNT 1 :MISS-COUNT 1 :EVICTION-COUNT 0 :HIT-RATE 0.5)
;;;
;;; ;; Clear cache
;;; (cache-clear *cache*)
