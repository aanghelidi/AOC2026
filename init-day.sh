
#!/usr/bin/env bash
set -euo pipefail

dir="day${1:?Usage: ./init-day.sh 02}"

mkdir "$dir"
cat >"$dir/dune" <<'EOF'
(executable
 (name main)
 (libraries aoc))
EOF
touch "$dir"/{main.ml,example.txt,input.txt}
