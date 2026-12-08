#!/bin/bash

read -r program < ../input.txt

declare -A index=([r]=0 [o]=1 [y]=2 [g]=3 [b]=4 [v]=5)

# Part 1: follow the program as written.
pos=0
part1=0
for ((i = 0; i < ${#program}; i++)); do
    target=${index[${program:i:1}]}
    d=$(( ((target - pos + 5) % 6) + 1 ))
    (( part1 += d ))
    pos=$target
done

# Part 2: always take the furthest available instruction.
counts=(0 0 0 0 0 0)
for ((i = 0; i < ${#program}; i++)); do
    (( counts[${index[${program:i:1}]}]++ ))
done

pos=0
part2=0
for ((n = ${#program}; n > 0; n--)); do
    # Distances 6, 5, ... 1 correspond to colors pos, pos-1, ... pos+1.
    for ((d = 6; d >= 1; d--)); do
        target=$(( (pos + d) % 6 ))
        if (( counts[target] > 0 )); then
            (( counts[target]-- ))
            (( part2 += d ))
            pos=$target
            break
        fi
    done
done

echo "Part 1: $part1"
echo "Part 2: $part2"
