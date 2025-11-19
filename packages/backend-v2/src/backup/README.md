# Backup and Restore System

Comprehensive backup and restore functionality for Hemis.

## Features

### Backup Operations
- **Manual Backups**: Create on-demand backups
- **Auto-Backups**: Scheduled automatic backups
- **Retention Policy**: Keep last N backups
- **Export**: JSON and Markdown export formats
- **Git Integration**: Version control for backups

### Restore Operations
- **Full Restore**: Restore entire database
- **Selective Restore**: Restore specific notes
- **Preview**: View backup contents before restoring
- **Verification**: Integrity checking before restore
- **Comparison**: Compare two backups
- **Restore History**: Track all restore operations

## API Endpoints

### Backup Management

#### Create Backup
```json
{
  "jsonrpc": "2.0",
  "method": "backup.create",
  "params": {},
  "id": 1
}
```

Response:
```json
{
  "jsonrpc": "2.0",
  "result": {
    "file": "/path/to/backup.db",
    "filename": "hemis-20250119-120000.db",
    "date": 3912345678,
    "date_string": "2025-01-19 12:00",
    "size": 1048576,
    "size_mb": 1.0,
    "note_count": 250,
    "tag_count": 45
  },
  "id": 1
}
```

#### List Backups
```json
{
  "jsonrpc": "2.0",
  "method": "backup.list",
  "params": {"limit": 10},
  "id": 2
}
```

#### Get Backup Info
```json
{
  "jsonrpc": "2.0",
  "method": "backup.info",
  "params": {
    "file": "/path/to/backup.db"
  },
  "id": 3
}
```

#### Verify Backup
```json
{
  "jsonrpc": "2.0",
  "method": "backup.verify",
  "params": {
    "file": "/path/to/backup.db"
  },
  "id": 4
}
```

Response:
```json
{
  "jsonrpc": "2.0",
  "result": {
    "file_exists": true,
    "is_sqlite": true,
    "has_notes_table": true,
    "has_tags_table": true,
    "has_note_tags_table": true,
    "integrity_ok": true,
    "note_count": 250,
    "tag_count": 45,
    "valid": true
  },
  "id": 4
}
```

#### Preview Backup
```json
{
  "jsonrpc": "2.0",
  "method": "backup.preview",
  "params": {
    "file": "/path/to/backup.db",
    "limit": 100
  },
  "id": 5
}
```

Response includes sample notes and tags from the backup.

### Restore Operations

#### Full Restore
```json
{
  "jsonrpc": "2.0",
  "method": "backup.restore",
  "params": {
    "file": "/path/to/backup.db",
    "verify": true
  },
  "id": 6
}
```

**WARNING**: This will replace your current database!

#### Selective Restore
```json
{
  "jsonrpc": "2.0",
  "method": "backup.restore-selective",
  "params": {
    "file": "/path/to/backup.db",
    "note_ids": [1, 5, 10, 23],
    "merge": true
  },
  "id": 7
}
```

- `merge: true` - Create new notes (new IDs)
- `merge: false` - Replace existing notes (same IDs)

#### Restore History
```json
{
  "jsonrpc": "2.0",
  "method": "backup.restore-history",
  "params": {"limit": 20},
  "id": 8
}
```

### Analysis

#### Compare Backups
```json
{
  "jsonrpc": "2.0",
  "method": "backup.compare",
  "params": {
    "file1": "/path/to/backup1.db",
    "file2": "/path/to/backup2.db"
  },
  "id": 9
}
```

Response shows notes unique to each backup and shared notes.

#### Suggest Backup
```json
{
  "jsonrpc": "2.0",
  "method": "backup.suggest",
  "params": {},
  "id": 10
}
```

Returns info about the most recent backup.

#### Find Backup by Date
```json
{
  "jsonrpc": "2.0",
  "method": "backup.find-by-date",
  "params": {
    "date": "2025-01-15"
  },
  "id": 11
}
```

Finds backup closest to the specified date.

### Auto-Backup Control

#### Start Auto-Backup
```json
{
  "jsonrpc": "2.0",
  "method": "backup.auto-start",
  "params": {
    "interval": 3600,
    "retention": 7
  },
  "id": 12
}
```

- `interval`: Seconds between backups (default: 3600 = 1 hour)
- `retention`: Number of backups to keep (default: 7)

#### Stop Auto-Backup
```json
{
  "jsonrpc": "2.0",
  "method": "backup.auto-stop",
  "params": {},
  "id": 13
}
```

#### Auto-Backup Status
```json
{
  "jsonrpc": "2.0",
  "method": "backup.auto-status",
  "params": {},
  "id": 14
}
```

Response:
```json
{
  "jsonrpc": "2.0",
  "result": {
    "enabled": true,
    "interval": 3600,
    "retention": 7,
    "last_backup": 3912345678,
    "backup_count": 7,
    "next_backup": 3912349278
  },
  "id": 14
}
```

## Usage Examples

### TypeScript Client

```typescript
import { HemisAPIClient } from '@hemis/client'

const client = new HemisAPIClient()

// Create backup
const backup = await client.createBackup()
console.log(`Backup created: ${backup.filename}`)

// List backups
const { backups } = await client.listBackups({ limit: 10 })

// Preview backup
const preview = await client.previewBackup({ file: backups[0].file })
console.log(`Backup contains ${preview.notes_total} notes`)

// Verify backup
const verification = await client.verifyBackup({ file: backups[0].file })
if (verification.valid) {
  // Restore
  await client.restoreBackup({ file: backups[0].file })
}

// Selective restore
await client.restoreSelective({
  file: backups[0].file,
  note_ids: [1, 2, 3],
  merge: true
})
```

### Common Lisp

```lisp
;; Create backup
(hemis-v2.backup:create-backup)

;; List backups
(hemis-v2.backup:list-backups)

;; Preview backup
(let ((backup-file (first (hemis-v2.backup:list-backups))))
  (hemis-v2/backup/restore:preview-backup backup-file :limit 50))

;; Verify before restore
(let ((backup-file (first (hemis-v2.backup:list-backups))))
  (when (gethash "valid" (hemis-v2/backup/restore:verify-backup backup-file))
    (hemis-v2/backup/restore:restore-full-backup backup-file)))

;; Selective restore
(hemis-v2/backup/restore:restore-selective
  (first (hemis-v2.backup:list-backups))
  '(1 5 10)
  :merge t)

;; Start auto-backup (every hour, keep 7 backups)
(hemis-v2.backup:start-auto-backup :interval 3600 :retention 7)

;; Check status
(hemis-v2.backup:auto-backup-status)
```

### cURL Examples

```bash
# Create backup
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "backup.create",
    "params": {},
    "id": 1
  }'

# List backups
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "backup.list",
    "params": {"limit": 5},
    "id": 2
  }'

# Preview backup
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "backup.preview",
    "params": {
      "file": "/path/to/backup.db",
      "limit": 10
    },
    "id": 3
  }'

# Restore backup
curl -X POST http://localhost:7777/api/v1 \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "backup.restore",
    "params": {
      "file": "/path/to/backup.db",
      "verify": true
    },
    "id": 4
  }'
```

## Backup File Format

Backups are standard SQLite database files with this naming convention:
```
hemis-YYYYMMDD-HHMMSS.db
```

Example: `hemis-20250119-120530.db`

## Storage Location

Default backup directory:
```
~/.hemis/backups/
```

Configure via:
```lisp
(setf hemis-v2.backup:*backup-directory*
      "/custom/backup/path/")
```

## Best Practices

1. **Regular Backups**: Enable auto-backup for continuous protection
2. **Verify Before Restore**: Always verify backup integrity
3. **Safety Backups**: Full restore creates safety backup automatically
4. **Test Restores**: Periodically test restore process
5. **Off-site Backups**: Copy important backups to external storage
6. **Git Integration**: Use Git for version history

## Safety Features

### Pre-Restore Safety Backup

When performing a full restore, the system automatically creates a safety backup of your current database with the name:
```
hemis-before-restore-TIMESTAMP.db
```

This allows you to recover if the restore doesn't go as planned.

### Verification

The verify endpoint checks:
- File exists and is accessible
- Valid SQLite database format
- Required tables present (notes, tags, note_tags)
- Database integrity (via PRAGMA integrity_check)
- Note and tag counts

### Restore History

All restore operations are logged in restore history, including:
- Timestamp
- Backup file used
- Operation type (full/selective)
- Results (notes restored/skipped)

## Troubleshooting

### Backup Failed

```
Error: Backup creation failed
```

Check:
1. Database file is accessible
2. Backup directory exists and is writable
3. Sufficient disk space
4. No file system errors

### Restore Failed

```
Error: Restore failed
```

Check:
1. Backup file exists and is valid
2. Database is not locked by another process
3. Sufficient disk space
4. Backup verification passed

### Auto-Backup Not Running

```
Auto-backup not running
```

Start it with:
```lisp
(hemis-v2.backup:start-auto-backup)
```

Or via API:
```json
{"jsonrpc":"2.0","method":"backup.auto-start","params":{},"id":1}
```

## Integration with Plugins

Backup events trigger plugin hooks:
- `:on-backup` - After backup creation

Example plugin:
```lisp
(define-plugin backup-notifier
  :hooks
  `((:on-backup . ,(lambda (backup-info)
                     (send-notification
                      "Backup created"
                      (format nil "~A (~,2F MB)"
                             (gethash "filename" backup-info)
                             (gethash "size_mb" backup-info)))
                     backup-info))))
```

## Export/Import

In addition to database backups, you can export notes to portable formats:

```lisp
;; Export to JSON
(hemis-v2.backup:export-notes-json "my-notes.json")

;; Export to Markdown
(hemis-v2.backup:export-notes-markdown "notes-export/")

;; Import from JSON
(hemis-v2.backup:import-notes-json "my-notes.json")
```

These are useful for:
- Sharing notes with others
- Migrating to different systems
- Version control in human-readable format
