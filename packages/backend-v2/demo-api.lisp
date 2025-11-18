#!/usr/bin/env sbcl --script

;;; Demo script showing Hemis v2 API usage

(require :asdf)
(load "~/quicklisp/setup.lisp")

(format t "Loading Hemis v2...~%")
(ql:quickload '(:hemis-v2) :silent t)

(format t "~%=== Hemis v2 API Demo ===~%~%")

;;; Initialize database
(format t "1. Initializing database...~%")
(hemis-v2.notes:init-database "demo.db")

;;; Create some notes
(format t "~%2. Creating notes...~%")
(let ((note1 (hemis-v2.notes:create-note
              :title "Algorithm Complexity"
              :content "This function uses O(n) time complexity."
              :file-path "/src/utils.js"
              :ast-node-id "func-calculate-total"
              :ast-node-type "function_declaration"
              :color "#EF4444"))
      (note2 (hemis-v2.notes:create-note
              :title "Related Functions"
              :content "This function is called by processOrder."
              :file-path "/src/utils.js"
              :ast-node-id "func-calculate-total"
              :ast-node-type "function_declaration"
              :color "#22C55E")))

  (format t "  Created note ~A: ~A~%"
          (hemis-v2.notes:note-id note1)
          (hemis-v2.notes:note-title note1))
  (format t "  Created note ~A: ~A~%"
          (hemis-v2.notes:note-id note2)
          (hemis-v2.notes:note-title note2))

  ;;; Create a note with a link
  (format t "~%3. Creating note with link...~%")
  (let ((note3 (hemis-v2.notes:create-note
                :title "Performance Notes"
                :content (format nil "See [[~A]id://~A] for complexity analysis."
                                (hemis-v2.notes:note-title note1)
                                (hemis-v2.notes:note-id note1))
                :file-path "/src/utils.js"
                :color "#3B82F6")))
    (hemis-v2.notes:update-note-links (hemis-v2.notes:note-id note3))
    (format t "  Created note ~A with link to note ~A~%"
            (hemis-v2.notes:note-id note3)
            (hemis-v2.notes:note-id note1))

    ;;; Check backlinks
    (format t "~%4. Checking backlinks...~%")
    (let ((backlinks (hemis-v2.notes:get-backlinks (hemis-v2.notes:note-id note1))))
      (format t "  Note ~A has ~A backlink(s)~%"
              (hemis-v2.notes:note-id note1)
              (length backlinks))
      (dolist (bl backlinks)
        (format t "    - ~A~%" (hemis-v2.notes:note-title bl))))))

;;; Create hierarchical tags
(format t "~%5. Creating hierarchical tags...~%")
(hemis-v2.tags:ensure-tag-hierarchy "performance/optimization")
(hemis-v2.tags:ensure-tag-hierarchy "performance/complexity")
(hemis-v2.tags:ensure-tag-hierarchy "architecture/frontend")
(format t "  Created tag hierarchy~%")

;;; Add tags to notes
(format t "~%6. Adding tags to notes...~%")
(let ((notes (hemis-v2.notes:list-notes)))
  (when (>= (length notes) 2)
    (hemis-v2.tags:add-tag-to-note (hemis-v2.notes:note-id (first notes))
                                    "performance/complexity")
    (hemis-v2.tags:add-tag-to-note (hemis-v2.notes:note-id (second notes))
                                    "architecture/frontend")
    (format t "  Tagged notes~%")))

;;; Search notes
(format t "~%7. Searching notes...~%")
(let ((results (hemis-v2.notes:search-notes "function")))
  (format t "  Found ~A note(s) matching 'function'~%" (length results))
  (dolist (note results)
    (format t "    - ~A~%" (hemis-v2.notes:note-title note))))

;;; Parse code
(format t "~%8. Parsing code...~%")
(let ((code "function calculateTotal(items) {
  return items.reduce((sum, item) => sum + item.price, 0);
}

class ShoppingCart {
  constructor() {
    this.items = [];
  }
}"))
  (let ((ast (hemis-v2.ast:parse-string code "javascript")))
    (format t "  Parsed AST with ~A top-level node(s)~%"
            (length (hemis-v2.ast:ast-node-children ast)))
    (dolist (node (hemis-v2.ast:ast-node-children ast))
      (format t "    - ~A: ~A~%"
              (hemis-v2.ast:ast-node-type node)
              (hemis-v2.ast:ast-node-text node)))))

;;; Test API endpoints
(format t "~%9. Testing JSON-RPC API...~%")
(let ((params (make-hash-table :test 'equal)))
  (setf (gethash "title" params) "API Test Note")
  (setf (gethash "content" params) "Created via API")
  (let ((result (hemis-v2.api:notes-create params)))
    (format t "  API create result: ~A~%" (getf result :success))
    (when (getf result :success)
      (format t "  Created note with ID: ~A~%"
              (getf (getf result :note) :id)))))

;;; Summary
(format t "~%10. Summary...~%")
(let ((all-notes (hemis-v2.notes:list-notes)))
  (format t "  Total notes: ~A~%" (length all-notes)))

(let ((tag-tree (hemis-v2.tags:get-tag-tree)))
  (format t "  Total top-level tags: ~A~%" (length tag-tree)))

(format t "~%Demo complete! Database saved to demo.db~%")
(format t "~%To explore interactively:~%")
(format t "  sbcl --load demo-api.lisp~%")
(format t "  (hemis-v2.notes:list-notes)~%~%")

(hemis-v2.notes:close-database)
