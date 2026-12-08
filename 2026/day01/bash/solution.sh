#!/bin/bash
# Advent of Code 2026 day 1: multiply the IDs with the three highest / lowest counts.

input_file="../input.txt"

# "count id" pairs, ordered by count ascending
counts=$(grep -v '^$' "$input_file" | sort | uniq -c | sort -n -k1,1)

product() {
    local p=1 _count id
    while read -r _count id; do
        p=$(( p * id ))
    done
    echo "$p"
}

echo "Part 1: $(tail -n 3 <<< "$counts" | product)"
echo "Part 2: $(head -n 3 <<< "$counts" | product)"
