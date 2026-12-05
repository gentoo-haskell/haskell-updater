#!/bin/bash

d0="$(realpath "$(dirname "$0")")"
filters_path="${d0}/filters"

in_file="${d0}/haskell-updater.1.md"
out_file="${d0}/haskell-updater.1"

pandoc=(
	/usr/bin/pandoc
	--standalone
	--to=man
)

filter_args=()

for f in "${filters_path}"/*.lua; do
	filter_args+=(--lua-filter "$f")
done

"${pandoc[@]}" "${filter_args[@]}" "${in_file}" --output="${out_file}"
