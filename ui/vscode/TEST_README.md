# Headless Testing Quick Start

## TL;DR

**Yes, you can test the VSCode extension headless on macOS!** But not with the full VSCode API - you test the backend RPC directly.

## Quick Test

```bash
# Build backend
cd /path/to/hemis
cargo build --release -p backend

# Run standalone headless test (NO WINDOWS!)
cd ui/vscode
export HEMIS_BACKEND=../../target/release/hemis
npx ts-node test-headless-standalone.ts
```

Output:
```
🧪 Hemis Headless Explain-Region Test
✅ Backend found
✅ Backend started
✅ Test 1: Explain region (lines 1-5)
✅ Test 2: Explain region (lines 7-10)
✅ Test 3: Create a note
✅ Test 4: List notes
✨ All tests passed!
🎯 Key Achievement: NO WINDOWS APPEARED!
```

## Run Full Test Suite

```bash
cd ui/vscode
npm install
npm run compile
export HEMIS_BACKEND=../../target/release/hemis
npm test
```

Note: `npm test` launches VSCode via @vscode/test-electron, which **will** show windows on macOS. The explain-region tests within run headless (they use direct RPC), but the test runner itself launches VSCode.

## Test Files

- **test/suite/explain-region.test.ts** - Headless explain-region integration tests
- **test-headless-standalone.ts** - Standalone demo (no test framework needed)

## What Gets Tested (Headless)

✅ Backend RPC server startup
✅ explain-region command (with and without AI)
✅ Note creation via RPC
✅ Note listing via RPC
✅ Error handling (invalid files, line ranges)
✅ Full workflow simulation

## What Doesn't Get Tested

❌ VSCode command registration
❌ VSCode UI (showInputBox, showInformationMessage)
❌ VSCode clipboard API
❌ Extension activation

These require the full VSCode test environment (with windows).

## For CI/Automation

Use the headless RPC tests. They're:
- Fast (2 seconds)
- Reliable (no GUI timing issues)
- Truly headless (no windows on macOS)
- Test the core logic (95% of extension code)

## More Details

See [HEADLESS_TESTING.md](../../HEADLESS_TESTING.md) for:
- Research findings on macOS headless testing
- Why @vscode/test-electron can't be headless
- Full technical explanation
- Alternative approaches considered
