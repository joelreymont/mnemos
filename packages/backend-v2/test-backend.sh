#!/bin/bash
# Hemis v2 Backend Test Script
# Run this script with SBCL installed to test the backend headlessly

set -e

echo "==================================="
echo "Hemis v2 Backend Headless Test"
echo "==================================="
echo ""

# Check for SBCL
if ! command -v sbcl &> /dev/null; then
    echo "ERROR: SBCL not found. Please install SBCL first."
    exit 1
fi

# Check for Quicklisp
if [ ! -d ~/quicklisp ]; then
    echo "ERROR: Quicklisp not found at ~/quicklisp"
    echo "Please install Quicklisp from https://www.quicklisp.org/beta/"
    exit 1
fi

cd "$(dirname "$0")"

echo "1. Loading Hemis v2 system..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(push #P"./" asdf:*central-registry*)' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --eval '(format t "✓ System loaded successfully~%")' \
     --quit || { echo "✗ Failed to load system"; exit 1; }

echo ""
echo "2. Running unit tests..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(push #P"./" asdf:*central-registry*)' \
     --eval '(ql:quickload :hemis-v2/tests :silent t)' \
     --eval '(let ((results (hemis-v2/tests:run-all-tests)))
               (if (fiveam:results-status results)
                   (progn (format t "✓ All tests passed~%") (uiop:quit 0))
                   (progn (format t "✗ Some tests failed~%") (uiop:quit 1))))' \
     --quit || { echo "✗ Tests failed"; exit 1; }

echo ""
echo "3. Testing database initialization..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --eval '(hemis-v2.notes:init-database ":memory:")' \
     --eval '(format t "✓ Database initialized~%")' \
     --quit || { echo "✗ Database initialization failed"; exit 1; }

echo ""
echo "4. Testing note CRUD operations..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --eval '(hemis-v2.notes:init-database ":memory:")' \
     --eval '(let ((note (hemis-v2.notes:create-note
                           :title "Test Note"
                           :content "Test content with [[Link]id://123]")))
               (unless note (error "Failed to create note"))
               (format t "✓ Created note with ID ~D~%" (hemis-v2.notes:note-id note))
               (hemis-v2.notes:update-note-links (hemis-v2.notes:note-id note))
               (format t "✓ Updated note links~%")
               (let ((retrieved (hemis-v2.notes:get-note (hemis-v2.notes:note-id note))))
                 (unless retrieved (error "Failed to retrieve note"))
                 (format t "✓ Retrieved note~%"))
               (hemis-v2.notes:delete-note (hemis-v2.notes:note-id note))
               (format t "✓ Deleted note~%"))' \
     --quit || { echo "✗ CRUD operations failed"; exit 1; }

echo ""
echo "5. Testing AST parsing..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --eval '(let* ((code "function test() { return 42; }")
                    (ast (hemis-v2.ast:parse-string code "javascript")))
               (unless ast (error "Failed to parse code"))
               (format t "✓ Parsed JavaScript code~%")
               (format t "  AST type: ~A~%" (hemis-v2.ast:ast-node-type ast))
               (format t "  Children: ~D~%" (length (hemis-v2.ast:ast-node-children ast))))' \
     --quit || { echo "✗ AST parsing failed"; exit 1; }

echo ""
echo "6. Testing JSON-RPC API..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --eval '(hemis-v2.notes:init-database ":memory:")' \
     --eval '(let ((params (make-hash-table :test (quote equal))))
               (setf (gethash "title" params) "API Test")
               (setf (gethash "content" params) "Testing API")
               (let ((result (hemis-v2.api:notes-create params)))
                 (unless (getf result :success)
                   (error "API call failed"))
                 (format t "✓ API notes.create works~%")
                 (let ((note-id (getf (getf result :note) :id)))
                   (setf (gethash "id" params) note-id)
                   (let ((get-result (hemis-v2.api:notes-get params)))
                     (unless (getf get-result :success)
                       (error "API get failed"))
                     (format t "✓ API notes.get works~%")))))' \
     --quit || { echo "✗ API tests failed"; exit 1; }

echo ""
echo "7. Testing HTTP server startup (5 seconds)..."
sbcl --noinform --eval '(load "~/quicklisp/setup.lisp")' \
     --eval '(ql:quickload :hemis-v2 :silent t)' \
     --eval '(hemis-v2.api:start-http-server :port 7778 :database-path ":memory:")' \
     --eval '(format t "✓ HTTP server started on port 7778~%")' \
     --eval '(sleep 2)' \
     --eval '(hemis-v2.api:stop-http-server)' \
     --eval '(format t "✓ HTTP server stopped~%")' \
     --quit || { echo "✗ HTTP server test failed"; exit 1; }

echo ""
echo "==================================="
echo "All tests passed! ✓"
echo "==================================="
echo ""
echo "Backend is ready for integration testing."
echo "To start the server:"
echo "  cd packages/backend-v2"
echo "  ./start-server.lisp"
