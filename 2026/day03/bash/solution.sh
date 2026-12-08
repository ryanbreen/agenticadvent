#!/bin/bash

# Count squares whose four corners are all trees.
# For every unordered pair of trees treated as one edge, test the square on
# each side of it. Every square has four edges, so each is found four times.

input_file="../input.txt"

declare -a xs ys
declare -A tree
height=0
width=0

while IFS= read -r line; do
    [[ -z "$line" ]] && continue
    width=${#line}
    for ((x = 0; x < width; x++)); do
        if [[ "${line:x:1}" == "#" ]]; then
            xs+=("$x")
            ys+=("$height")
            tree["$x,$height"]=1
        fi
    done
    ((height++))
done < "$input_file"

n=${#xs[@]}
axis=0
any=0

for ((i = 0; i < n; i++)); do
    ax=${xs[i]} ay=${ys[i]}
    for ((j = i + 1; j < n; j++)); do
        bx=${xs[j]} by=${ys[j]}
        dx=$((bx - ax)) dy=$((by - ay))
        # Perpendicular offset (-dy, dx); the opposite side uses its negation.
        for s in 1 -1; do
            px=$((-dy * s)) py=$((dx * s))
            cx=$((bx + px)) cy=$((by + py))
            ((cx < 0 || cx >= width || cy < 0 || cy >= height)) && continue
            [[ -z "${tree["$cx,$cy"]}" ]] && continue
            ex=$((ax + px)) ey=$((ay + py))
            ((ex < 0 || ex >= width || ey < 0 || ey >= height)) && continue
            [[ -z "${tree["$ex,$ey"]}" ]] && continue
            ((any++))
            ((dx == 0 || dy == 0)) && ((axis++))
        done
    done
done

echo "Part 1: $((axis / 4))"
echo "Part 2: $((any / 4))"
