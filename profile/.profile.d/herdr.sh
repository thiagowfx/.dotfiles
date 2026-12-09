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

	# Rename the current Herdr tab. Empty name restores the automatic number.
	hrt() {
		if [ $# -eq 0 ]; then
			echo "usage: hrt <name...>" >&2
			return 2
		fi
		herdr-app "do" tab.rename --name "$*"
	}

fi
