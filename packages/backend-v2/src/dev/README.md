# Development Tools

Development utilities for Hemis.

## API Documentation Generator

Auto-generate API documentation from source code in multiple formats.

### Features

- **Markdown**: Human-readable API reference
- **HTML**: Styled web documentation
- **OpenAPI 3.0**: Machine-readable API specification

### Usage

#### Via Script

```bash
# Generate all formats
./scripts/generate-docs.sh

# Custom output directory
./scripts/generate-docs.sh ./custom-docs/
```

#### Via REPL

```lisp
(require :asdf)
(asdf:load-system :hemis-v2)

;; Generate all formats
(hemis-v2/dev/doc-generator:generate-api-docs)

;; Generate specific formats
(hemis-v2/dev/doc-generator:generate-api-docs
  :formats '(:markdown :openapi)
  :output-dir "./docs/api/")

;; Generate individual formats
(hemis-v2/dev/doc-generator:generate-markdown-docs "API.md")
(hemis-v2/dev/doc-generator:generate-html-docs "api.html")
(hemis-v2/dev/doc-generator:generate-openapi-spec "openapi.json")
```

#### Via CLI

```bash
cd packages/backend-v2

sbcl --eval "(require :asdf)" \
     --eval "(asdf:load-system :hemis-v2)" \
     --eval "(hemis-v2/dev/doc-generator:generate-api-docs)" \
     --quit
```

### Output Files

**Markdown (API.md):**
- Complete API reference
- Method descriptions
- Parameter tables
- Request/response examples
- Error codes

**HTML (api.html):**
- Styled web version
- Searchable (browser Ctrl+F)
- Responsive design
- Direct browser viewing

**OpenAPI 3.0 (openapi.json):**
- Machine-readable spec
- Swagger/OpenAPI compatible
- Tool integration support
- API client generation

### Customization

#### Update API Version

```lisp
(setf hemis-v2/dev/doc-generator:*api-version* "2.1.0")
```

#### Update Title/Description

```lisp
(setf hemis-v2/dev/doc-generator:*api-title*
      "Hemis Second Brain API")

(setf hemis-v2/dev/doc-generator:*api-description*
      "Custom description here")
```

### Integration

#### With Documentation Site

Copy generated docs to VitePress:

```bash
# Generate docs
./scripts/generate-docs.sh

# Copy to docs site
cp docs/api/API.md docs-site/api/reference.md
cp docs/api/openapi.json docs-site/public/
```

#### With CI/CD

Add to GitHub Actions:

```yaml
- name: Generate API Docs
  run: |
    cd packages/backend-v2
    sbcl --eval "(asdf:load-system :hemis-v2)" \
         --eval "(hemis-v2/dev/doc-generator:generate-api-docs)" \
         --quit

- name: Publish Docs
  uses: actions/upload-artifact@v2
  with:
    name: api-docs
    path: docs/api/
```

### API Coverage

Currently documented methods:

**Notes API:**
- notes.create
- notes.get
- notes.update
- notes.delete
- notes.list

**Search API:**
- search.notes
- search.fuzzy

**Tags API:**
- tags.list
- tags.notes

**Plugins API:**
- plugins.list
- plugins.enable
- plugins.disable

**Backup API:**
- backup.create
- backup.list
- backup.restore

### Extending

Add new methods to `extract-rpc-methods` in `doc-generator.lisp`:

```lisp
(push (list :method "new.method"
           :description "Method description"
           :params '((:param1 "type" "Description" t)
                    (:param2 "type" "Description" nil))
           :returns "Return type")
      methods)
```

### Example Output

**Markdown:**
```markdown
### notes.create

Create a new note

**Parameters:**

| Name | Type | Description | Required |
|------|------|-------------|----------|
| `title` | string | Note title | Yes |
| `content` | string | Note content | Yes |
| `tags` | array | Tags | No |

**Returns:** Note object

**Example Request:**

\`\`\`json
{
  "jsonrpc": "2.0",
  "method": "notes.create",
  "params": {
    "title": "value",
    "content": "value"
  },
  "id": 1
}
\`\`\`
```

### Tools & Viewers

**Markdown:**
- GitHub/GitLab (auto-rendered)
- VSCode with Markdown Preview
- Pandoc (convert to other formats)

**HTML:**
- Any web browser
- Serve with: `python -m http.server 8000`

**OpenAPI:**
- [Swagger Editor](https://editor.swagger.io/)
- [Redoc](https://redocly.github.io/redoc/)
- [Stoplight Studio](https://stoplight.io/)
- Postman (import spec)

### Benefits

1. **Always Up-to-Date**: Generate from source code
2. **Multiple Formats**: Choose what works best
3. **Automated**: Integrate with build process
4. **Consistent**: Uniform documentation style
5. **Machine-Readable**: Enable tool integration

## Hot Reload

Development server with automatic code reloading.

See `hot-reload.lisp` for details.

## API Documentation (Legacy)

Original API documentation utilities.

See `api-docs.lisp` for details.
