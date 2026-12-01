#!/usr/bin/env bash
set -euo pipefail

day="${1:?Usage: ./init-day.sh 02}"
dir="day$day"
year="${AOC_YEAR:-2026}" : "${AOC_SESSION:?Set AOC_SESSION in .env}"

mkdir -p "$dir"
if [[ ! -f $dir/dune ]]; then
	cat >"$dir/dune" <<'EOF'
(executable
 (name main)
 (libraries aoc))
EOF
fi
touch "$dir"/{main.ml,example.txt}

curl -fsS -b "session=$AOC_SESSION" -o "$dir/input.txt" \
	"https://adventofcode.com/$year/day/$((10#$day))/input"
