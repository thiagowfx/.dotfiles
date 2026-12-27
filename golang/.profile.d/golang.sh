#!/bin/sh

# Go: https://go.dev/
# Use ~/.go as GOPATH instead of the default ~/go, to keep $HOME tidy.
if command -v go >/dev/null 2>&1; then
	export GOPATH="$HOME/.go"
	mkdir -p "$GOPATH/bin"
	path_munge "$GOPATH/bin"
fi
