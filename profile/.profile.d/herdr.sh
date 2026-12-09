#!/bin/sh

if command -v herdr-app >/dev/null 2>&1; then
	# Rename the current Herdr space. Empty name restores Herdr's automatic name.
	hr() {
		if [ $# -eq 0 ]; then
			cat >&2 <<-'EOF'
				usage: hr <name...>

				Rename the current Herdr space.

				arguments:
				  <name...>  new space name; all arguments join with spaces
				  ""         empty name restores Herdr's automatic name

				examples:
				  hr api        name the space "api"
				  hr my space   name the space "my space"
				  hr ""         back to the automatic name
			EOF
			return 2
		fi
		herdr-app "do" space.rename --name "$*"
	}

	# Rename the current Herdr tab. Empty name restores the automatic number.
	hrt() {
		if [ $# -eq 0 ]; then
			cat >&2 <<-'EOF'
				usage: hrt <name...>

				Rename the current Herdr tab.

				arguments:
				  <name...>  new tab name; all arguments join with spaces
				  ""         empty name restores the automatic number

				examples:
				  hrt logs      name the tab "logs"
				  hrt build 2   name the tab "build 2"
				  hrt ""        back to the automatic number
			EOF
			return 2
		fi
		herdr-app "do" tab.rename --name "$*"
	}

fi
