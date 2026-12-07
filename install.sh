#!/bin/bash
# ClaudeCAD installer for macOS. Safe to run again to update.
set -euo pipefail
SRC="$(cd "$(dirname "$0")" && pwd)"
DEST="$HOME/ClaudeCAD"

mkdir -p "$DEST/queue" "$DEST/lisp" "$DEST/helper"
cp "$SRC/lisp/claudecad.lsp" "$DEST/lisp/"
cp "$SRC/helper/claudecad_server.py" "$DEST/helper/"

if command -v uv >/dev/null 2>&1; then
  uv venv --quiet --allow-existing --python 3.12 "$DEST/venv"
  uv pip install --quiet --python "$DEST/venv/bin/python" "mcp>=1.2"
else
  PY=python3
  if ! "$PY" -c 'import sys; sys.exit(0 if sys.version_info >= (3,10) else 1)'; then
    echo "Python 3.10+ is needed. Install it with:  brew install python  (or install uv: https://docs.astral.sh/uv/)" >&2
    exit 1
  fi
  [ -d "$DEST/venv" ] || "$PY" -m venv "$DEST/venv"
  "$DEST/venv/bin/pip" install --quiet --upgrade "mcp>=1.2"
fi

PYBIN="$DEST/venv/bin/python"
SERVER="$DEST/helper/claudecad_server.py"
cat <<MSG

Installed to $DEST

1) AutoCAD: run APPLOAD, add this file to the Startup Suite (Contents...):
     $DEST/lisp/claudecad.lsp
   Then type CC in AutoCAD. It should answer "ClaudeCAD: nothing queued."

2a) Claude Code:
     claude mcp add claudecad -- "$PYBIN" "$SERVER"

2b) Claude Desktop: add this under "mcpServers" in
    ~/Library/Application Support/Claude/claude_desktop_config.json, then restart Claude:
     "claudecad": { "command": "$PYBIN", "args": ["$SERVER"] }

3) First call from Claude will ask macOS for permission to control System Events
   and for Accessibility. Allow both for the app running Claude.
MSG
