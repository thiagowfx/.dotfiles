#!/bin/sh

if command -v herdr-app >/dev/null 2>&1; then
	# Rename the current Herdr space. Empty name restores Herdr's automatic name.
	hr() {
		if [ $# -eq 0 ]; then
			echo "usage: hr <name...>" >&2
			return 2
		fi
		herdr-app "do" space.rename --name "$*"
	}
fi
