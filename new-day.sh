#!/usr/bin/env bash
set -euo pipefail

day=$(printf "day%02d" "$((10#$1))")
mkdir -p "$day"
touch "$day/input.txt" "$day/example.txt"

[ -f "$day/Solution.hs" ] || cat > "$day/Solution.hs" <<'EOF'
import AoC

parse :: String -> String
parse = id

part1 :: String -> Int
part1 = undefined

part2 :: String -> Int
part2 = undefined

main :: IO ()
main = runDay parse part1 part2
EOF

grep -q "executable $day\$" aoc2026.cabal || cat >> aoc2026.cabal <<EOF

executable $day
    import:           shared
    hs-source-dirs:   $day
    main-is:          Solution.hs
    build-depends:    aoc2026
EOF

echo "$day kész"