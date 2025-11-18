(in-package #:hemis-v2/tests)

(def-suite ast-parsing-tests
  :description "AST parsing tests"
  :in hemis-v2-tests)

(in-suite ast-parsing-tests)

(test parse-javascript-functions
  (let ((code "function calculateTotal(items) {
  return items.reduce((sum, item) => sum + item.price, 0);
}

function applyDiscount(total, percent) {
  return total * (1 - percent / 100);
}"))
    (let ((ast (hemis-v2.ast:parse-string code "javascript")))
      (is (typep ast 'hemis-v2.ast:ast-node))
      (is (string= "program" (hemis-v2.ast:ast-node-type ast)))
      (let ((children (hemis-v2.ast:ast-node-children ast)))
        (is (>= (length children) 2))
        (is (string= "function_declaration"
                    (hemis-v2.ast:ast-node-type (first children))))))))

(test parse-javascript-classes
  (let ((code "class ShoppingCart {
  constructor() {
    this.items = [];
  }
}"))
    (let ((ast (hemis-v2.ast:parse-string code "javascript")))
      (let ((children (hemis-v2.ast:ast-node-children ast)))
        (is (>= (length children) 1))
        (is (string= "class_declaration"
                    (hemis-v2.ast:ast-node-type (first children))))))))

(test get-node-at-position
  (let ((code "function test() {
  return 42;
}"))
    (let ((ast (hemis-v2.ast:parse-string code "javascript")))
      (let ((node (hemis-v2.ast:get-node-at-position ast 1 0)))
        (is-true node)
        (when node
          (is (string= "function_declaration"
                      (hemis-v2.ast:ast-node-type node))))))))

(test node-tracking
  (hemis-v2.ast:clear-tracked-nodes "/test/file.js")
  (let ((node (hemis-v2.ast:make-ast-node
               "test-1"
               "function_declaration"
               '(:start (:line 1 :column 0) :end (:line 3 :column 1))
               :text "testFunc")))
    (hemis-v2.ast:track-node "/test/file.js" node)
    (let ((tracked (hemis-v2.ast:get-tracked-nodes "/test/file.js")))
      (is (= 1 (length tracked)))
      (is (string= "test-1" (hemis-v2.ast:ast-node-id (first tracked)))))
    (hemis-v2.ast:untrack-node "/test/file.js" "test-1")
    (is (null (hemis-v2.ast:get-tracked-nodes "/test/file.js")))))

(test node-to-plist
  (let ((node (hemis-v2.ast:make-ast-node
               "test-1"
               "function_declaration"
               '(:start (:line 1 :column 0) :end (:line 3 :column 1))
               :text "testFunc")))
    (let ((plist (hemis-v2.ast:node-to-plist node)))
      (is (getf plist :id))
      (is (getf plist :type))
      (is (getf plist :range))
      (is (string= "test-1" (getf plist :id)))
      (is (string= "function_declaration" (getf plist :type))))))
