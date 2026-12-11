#!/usr/bin/env bash
# Fail if a top-level directory is missing from the Justfile's
# packages/packages_no_stow lists.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
rc=0
pkgs=$(sed -nE 's/^(packages|packages_no_stow) := "(.*)"$/\2/p' Justfile | tr ' ' '\n')
for d in $(find . -mindepth 1 -maxdepth 1 -type d -not -name '.*' | sed 's|^\./||' | sort); do
  if ! grep -qx "$d" <<<"$pkgs"; then
    echo "Justfile: '${d}' missing from packages/packages_no_stow lists" >&2
    rc=1
  fi
done
exit $rc
