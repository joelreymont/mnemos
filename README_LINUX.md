# Hemis Linux Distribution

Build and distribute Hemis for Linux as a standalone binary package.

## Quick Start

```bash
# Build the Linux distribution
make linux

# Test it
cd dist/hemis-linux
./hemis
```

The app will start on http://localhost:7777. Open this URL in your browser to use Hemis.

## Requirements

### Build Machine

- **SBCL** 2.2.9+ - `sudo apt-get install sbcl` or `brew install sbcl`
- **Quicklisp** - https://www.quicklisp.org/beta/
- **Node.js** 18+ and npm - `sudo apt-get install nodejs npm`

### Runtime (End Users)

- Any Linux x86_64 system
- Web browser
- **No** SBCL or Node.js required!

## Building

### Default Build

```bash
make linux
```

This creates `dist/hemis-linux/` with the following structure:

```
hemis-linux/
├── hemis                    # Launcher script
├── bin/
│   └── hemis                # SBCL binary (~50-100 MB)
├── static/
│   ├── index.html           # Frontend
│   └── assets/
├── data/                    # Database directory (created on first run)
└── README.txt
```

### Tarball for Distribution

The build process automatically creates:

```
dist/hemis-linux-x86_64.tar.gz
```

This tarball contains everything needed to run Hemis.

### Clean Build

```bash
make linux-clean   # Clean previous builds
make linux         # Build fresh
```

## Distribution

### Option 1: Tarball

```bash
# Build tarball
make linux

# Distribute
cp dist/hemis-linux-x86_64.tar.gz /path/to/distribute/
```

Users extract and run:

```bash
tar -xzf hemis-linux-x86_64.tar.gz
cd hemis-linux
./hemis
```

### Option 2: Directory Copy

```bash
# Copy the entire directory
cp -r dist/hemis-linux /path/to/distribute/hemis
```

Users run:

```bash
cd hemis
./hemis
```

### Option 3: DEB Package (Future)

Create a Debian package for apt installation:

```bash
# To be implemented
make linux-deb
sudo dpkg -i dist/hemis_2.0.0_amd64.deb
```

### Option 4: AppImage (Future)

Create a universal Linux binary:

```bash
# To be implemented
make linux-appimage
./Hemis-x86_64.AppImage
```

## Running

### Option 1: Default

```bash
cd hemis-linux
./hemis
```

Server starts on http://localhost:7777

### Option 2: Custom Port

```bash
HEMIS_PORT=8080 ./hemis
```

### Option 3: Custom Database

```bash
HEMIS_DB=/path/to/my-notes.db ./hemis
```

### Option 4: All Options

```bash
HEMIS_PORT=8080 HEMIS_DB=/tmp/test.db ./hemis
```

## Environment Variables

| Variable | Description | Default |
|----------|-------------|---------|
| `HEMIS_PORT` | Server port | 7777 |
| `HEMIS_DB` | Database file path | data/hemis.db |
| `HEMIS_STATIC` | Static files directory | static/ |

## Command Line Options

```bash
# Show help
./hemis --help

# Show version
./hemis --version
```

## Installation for End Users

### System-Wide Installation

```bash
# Extract
tar -xzf hemis-linux-x86_64.tar.gz

# Move to opt
sudo mv hemis-linux /opt/hemis

# Create symlink
sudo ln -s /opt/hemis/hemis /usr/local/bin/hemis

# Run from anywhere
hemis
```

### User Installation

```bash
# Extract to home directory
tar -xzf hemis-linux-x86_64.tar.gz
mv hemis-linux ~/hemis

# Add to PATH
echo 'export PATH="$HOME/hemis:$PATH"' >> ~/.bashrc
source ~/.bashrc

# Run from anywhere
hemis
```

### Desktop Integration (Optional)

Create `~/.local/share/applications/hemis.desktop`:

```desktop
[Desktop Entry]
Name=Hemis
Comment=Second Brain for Code
Exec=/opt/hemis/hemis
Icon=/opt/hemis/icon.png
Terminal=false
Type=Application
Categories=Development;
```

## Binary Details

### Binary Size

The SBCL binary is 50-100 MB compressed due to including the full Common Lisp runtime. This is normal for SBCL applications and allows the binary to run on any Linux system without dependencies.

### Portability

The binary is statically linked and includes all dependencies except:
- Linux kernel (any modern kernel works)
- Standard C library (glibc)

It should run on any x86_64 Linux distribution:
- ✅ Ubuntu 18.04+
- ✅ Debian 10+
- ✅ Fedora 30+
- ✅ CentOS 8+
- ✅ Arch Linux
- ✅ openSUSE

### First Run

The first launch may take a few seconds to initialize the database. The `data/` directory and `hemis.db` file will be created automatically.

## Data Storage

### Default Location

- Database: `data/hemis.db` (relative to hemis-linux directory)
- Logs: stdout/stderr

### Custom Location

```bash
# Use a different database location
HEMIS_DB=~/Documents/hemis-notes.db ./hemis

# Or set permanently
export HEMIS_DB=~/Documents/hemis-notes.db
./hemis
```

### Backup

Simply copy the database file:

```bash
cp data/hemis.db data/hemis.db.backup
```

## Development

For development with hot reload:

```bash
make develop
```

This starts:
- Backend server on http://localhost:7777 (auto-restart on code changes)
- Frontend dev server on http://localhost:3000 (auto-reload on file changes)

## Troubleshooting

### "SBCL not found" (During Build)

```bash
sudo apt-get install sbcl
```

### "Quicklisp not found" (During Build)

Install Quicklisp:

```bash
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
# In REPL:
(quicklisp-quickstart:install)
(ql:add-to-init-file)
(quit)
```

### Port 7777 already in use

```bash
# Use a different port
HEMIS_PORT=8080 ./hemis
```

### Permission denied

```bash
chmod +x hemis
chmod +x bin/hemis
```

### Binary won't run

Check if you're on x86_64:

```bash
uname -m
# Should output: x86_64
```

For other architectures (ARM, etc.), you'll need to rebuild on that architecture.

### Build fails

```bash
# Clean and retry
make linux-clean
make install-backend  # Reinstall dependencies
make linux            # Build again
```

## Makefile Targets

### Linux Distribution

```bash
make linux              # Build Linux distribution
make linux-test         # Build and test
make linux-clean        # Clean build artifacts
```

### Development

```bash
make develop            # Start dev mode (hot reload)
make dev                # Start dev mode (alias)
make stop-dev           # Stop development environment
```

### Other Targets

```bash
make help               # Show all commands
make status             # Show project status
make test               # Run all tests
```

## Architecture

```
┌─────────────────────────────────────────┐
│         hemis-linux Directory           │
├─────────────────────────────────────────┤
│  hemis (launcher script)                │
│  ├─ Sets HEMIS_STATIC, HEMIS_DB         │
│  └─ Executes bin/hemis                  │
│                                          │
│  bin/hemis (SBCL binary)                │
│  ┌───────────────────────────────────┐  │
│  │  Common Lisp Backend              │  │
│  │  - HTTP Server (Hunchentoot)      │  │
│  │  - JSON-RPC API                   │  │
│  │  - SQLite Database                │  │
│  │  - Static File Serving            │  │
│  └───────────────────────────────────┘  │
│                                          │
│  static/                                 │
│  ┌───────────────────────────────────┐  │
│  │  React Frontend                   │  │
│  │  - Monaco Editor                  │  │
│  │  - Note Browser                   │  │
│  │  - File Browser                   │  │
│  └───────────────────────────────────┘  │
│                                          │
│  data/                                   │
│  └─ hemis.db (SQLite database)          │
└─────────────────────────────────────────┘

User accesses: http://localhost:7777
```

## Features

- ✅ Single-directory distribution
- ✅ Self-contained (includes all dependencies)
- ✅ No installation required
- ✅ Portable across Linux distributions
- ✅ Static file serving (frontend integrated)
- ✅ Command-line options (--help, --version)
- ✅ Environment variable configuration
- ✅ Graceful shutdown (Ctrl+C handling)
- ✅ Works on any x86_64 Linux system

## Future Enhancements

- [ ] DEB package for Debian/Ubuntu
- [ ] RPM package for Fedora/RHEL
- [ ] AppImage for universal Linux binary
- [ ] Snap package
- [ ] Flatpak package
- [ ] ARM64 build
- [ ] systemd service file
- [ ] Desktop icon
- [ ] Auto-updater

## Comparison with macOS Build

| Feature | macOS | Linux |
|---------|-------|-------|
| Distribution | .app bundle | Directory + tarball |
| Size | ~100 MB | ~100 MB |
| Installation | Drag to Applications | Extract tarball |
| Launcher | macOS app | Shell script |
| Portability | macOS 10.13+ | Any x86_64 Linux |
| Signing | Code signing available | Not applicable |

## See Also

- [README_MACOS_APP.md](README_MACOS_APP.md) - macOS build documentation
- [MACOS_APP_PLAN.md](MACOS_APP_PLAN.md) - Implementation plan
- [GETTING_STARTED_V2.md](GETTING_STARTED_V2.md) - General getting started guide
- [HEADLESS_TESTING.md](HEADLESS_TESTING.md) - Testing documentation

---

**Built with:** SBCL, Common Lisp, React, TypeScript, Hunchentoot, SQLite

**License:** [TBD]
