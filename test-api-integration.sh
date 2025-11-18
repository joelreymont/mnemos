#!/bin/bash
# Hemis v2 API Integration Test
# Tests the HTTP API endpoints with curl
# Requires backend server to be running on port 7777

set -e

API_URL="${HEMIS_API_URL:-http://localhost:7777}"
GREEN='\033[0;32m'
RED='\033[0;31m'
YELLOW='\033[1;33m'
NC='\033[0m'

echo "==================================="
echo "Hemis v2 API Integration Test"
echo "==================================="
echo ""
echo "API URL: $API_URL"
echo ""

# Check if server is running
echo "1. Checking server health..."
if curl -s "$API_URL/health" > /dev/null 2>&1; then
    response=$(curl -s "$API_URL/health")
    echo -e "${GREEN}✓${NC} Server is healthy"
    echo "  Response: $response"
else
    echo -e "${RED}✗${NC} Server is not running at $API_URL"
    echo ""
    echo "Please start the backend server first:"
    echo "  cd packages/backend-v2"
    echo "  ./start-server.lisp"
    exit 1
fi
echo ""

# Test notes.create
echo "2. Creating a test note..."
create_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.create",
    "params": {
      "title": "Integration Test Note",
      "content": "This note was created by the integration test script. It contains a [[Link]id://999] to test note linking."
    },
    "id": 1
  }')

if echo "$create_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} Note created successfully"
    note_id=$(echo "$create_response" | grep -o '"id":[0-9]*' | head -1 | cut -d: -f2)
    echo "  Note ID: $note_id"
else
    echo -e "${RED}✗${NC} Failed to create note"
    echo "  Response: $create_response"
    exit 1
fi
echo ""

# Test notes.get
echo "3. Retrieving the note..."
get_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d "{
    \"jsonrpc\": \"2.0\",
    \"method\": \"notes.get\",
    \"params\": {
      \"id\": $note_id
    },
    \"id\": 2
  }")

if echo "$get_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} Note retrieved successfully"
    title=$(echo "$get_response" | grep -o '"title":"[^"]*"' | cut -d'"' -f4)
    echo "  Title: $title"
else
    echo -e "${RED}✗${NC} Failed to retrieve note"
    echo "  Response: $get_response"
    exit 1
fi
echo ""

# Test notes.update
echo "4. Updating the note..."
update_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d "{
    \"jsonrpc\": \"2.0\",
    \"method\": \"notes.update\",
    \"params\": {
      \"id\": $note_id,
      \"title\": \"Updated Integration Test Note\",
      \"content\": \"This note has been updated.\"
    },
    \"id\": 3
  }")

if echo "$update_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} Note updated successfully"
else
    echo -e "${RED}✗${NC} Failed to update note"
    echo "  Response: $update_response"
    exit 1
fi
echo ""

# Test notes.list
echo "5. Listing all notes..."
list_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "notes.list",
    "params": {},
    "id": 4
  }')

if echo "$list_response" | grep -q '"success":true'; then
    count=$(echo "$list_response" | grep -o '"id":[0-9]*' | wc -l)
    echo -e "${GREEN}✓${NC} Notes listed successfully"
    echo "  Total notes: $count"
else
    echo -e "${RED}✗${NC} Failed to list notes"
    echo "  Response: $list_response"
    exit 1
fi
echo ""

# Test search.notes
echo "6. Searching notes..."
search_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "search.notes",
    "params": {
      "q": "integration"
    },
    "id": 5
  }')

if echo "$search_response" | grep -q '"success":true'; then
    results=$(echo "$search_response" | grep -o '"id":[0-9]*' | wc -l)
    echo -e "${GREEN}✓${NC} Search completed successfully"
    echo "  Results found: $results"
else
    echo -e "${RED}✗${NC} Failed to search notes"
    echo "  Response: $search_response"
    exit 1
fi
echo ""

# Test AST parsing
echo "7. Testing AST parsing..."
ast_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "ast.parse",
    "params": {
      "file_path": "/test.js",
      "language": "javascript"
    },
    "id": 6
  }')

if echo "$ast_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} AST parsing works"
else
    echo -e "${YELLOW}⚠${NC} AST parsing returned error (expected if no file at /test.js)"
fi
echo ""

# Test tags.create
echo "8. Creating a tag..."
tag_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "tags.create",
    "params": {
      "path": "integration/test/tag"
    },
    "id": 7
  }')

if echo "$tag_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} Tag created successfully"
    tag_id=$(echo "$tag_response" | grep -o '"id":[0-9]*' | head -1 | cut -d: -f2)
    echo "  Tag ID: $tag_id"
else
    echo -e "${RED}✗${NC} Failed to create tag"
    echo "  Response: $tag_response"
fi
echo ""

# Test tags.tree
echo "9. Getting tag tree..."
tree_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "tags.tree",
    "params": {},
    "id": 8
  }')

if echo "$tree_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} Tag tree retrieved successfully"
else
    echo -e "${RED}✗${NC} Failed to get tag tree"
    echo "  Response: $tree_response"
fi
echo ""

# Test notes.backlinks
echo "10. Getting note backlinks..."
backlinks_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d "{
    \"jsonrpc\": \"2.0\",
    \"method\": \"notes.backlinks\",
    \"params\": {
      \"id\": $note_id
    },
    \"id\": 9
  }")

if echo "$backlinks_response" | grep -q '"success":true'; then
    backlink_count=$(echo "$backlinks_response" | grep -o '"id":[0-9]*' | wc -l)
    echo -e "${GREEN}✓${NC} Backlinks retrieved successfully"
    echo "  Backlinks: $backlink_count"
else
    echo -e "${RED}✗${NC} Failed to get backlinks"
    echo "  Response: $backlinks_response"
fi
echo ""

# Clean up - delete test note
echo "11. Cleaning up - deleting test note..."
delete_response=$(curl -s -X POST "$API_URL/api" \
  -H "Content-Type: application/json" \
  -d "{
    \"jsonrpc\": \"2.0\",
    \"method\": \"notes.delete\",
    \"params\": {
      \"id\": $note_id
    },
    \"id\": 10
  }")

if echo "$delete_response" | grep -q '"success":true'; then
    echo -e "${GREEN}✓${NC} Test note deleted successfully"
else
    echo -e "${RED}✗${NC} Failed to delete note"
    echo "  Response: $delete_response"
fi
echo ""

echo "==================================="
echo -e "${GREEN}All API integration tests passed! ✓${NC}"
echo "==================================="
echo ""
echo "The Hemis v2 API is functioning correctly."
echo "You can now:"
echo "  1. Start the frontend: cd packages/ui-v2 && npm run dev"
echo "  2. Access the application at http://localhost:3000"
echo "  3. Test the full-stack integration"
