#!/usr/bin/env bash
# Fail if a file hardcodes a macOS home path (/Users/<name>); use ~ or $HOME instead.
set -euo pipefail
rc=0
for f in "$@"; do
  if grep -nE '/Users/[A-Za-z0-9._-]+' "$f"; then
    rc=1
  fi
done
if [ "$rc" -ne 0 ]; then
  echo "hardcoded home path found; use ~ or \$HOME instead" >&2
fi
exit $rc
