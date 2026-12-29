#!/usr/bin/env bash
# Remove absolute LC_RPATH entries from Mach-O files in an app bundle.
#
# Makefile.macos-helper rewrites every dependency to @executable_path/..., so
# rpaths that point to build machine paths (e.g. /Users/runner/work/...) are
# no longer needed. If left in, dyld still searches them, so anyone who could
# create such a path on the user's machine could inject a library.
# Relative rpaths (@executable_path, @loader_path) are kept.
#
# Usage: strip-rpaths.sh <dir-with-binaries>

set -euo pipefail

dir="${1:?usage: $0 <dir>}"

for f in "$dir"/*; do
	[ -f "$f" ] || continue
	file -b "$f" | grep -q 'Mach-O' || continue
	otool -l "$f" \
		| sed -n '/cmd LC_RPATH/,/path /s/^ *path \(.*\) (offset [0-9]*)$/\1/p' \
		| while IFS= read -r rpath; do
			case "$rpath" in
			/*)
				echo "removing rpath $rpath from $(basename "$f")"
				install_name_tool -delete_rpath "$rpath" "$f"
				;;
			esac
		done
done
