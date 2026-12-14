#!/usr/bin/env bash
# Advent of Code 2026 day 10: Icy Expanse
set -u

input_file="$(dirname "${BASH_SOURCE[0]}")/../input.txt"

# Per-region state (rebuilt for every region)
declare -A open dist zob nearest
declare -a robots shelters offsets
width=0
cells=0

# Fill the lookup tables from the rows of one region.
load_region() {
    local -a rows=("$@")
    local row y x ch
    open=() dist=() zob=() nearest=()
    robots=() shelters=()
    width=${#rows[0]}
    offsets=(-"$width" "$width" -1 1)
    RANDOM=2026
    for y in "${!rows[@]}"; do
        row=${rows[y]}
        for ((x = 0; x < width; x++)); do
            ch=${row:x:1}
            [[ $ch == '#' ]] && continue
            open[$((y * width + x))]=1
            [[ $ch == '@' ]] && robots+=($((y * width + x)))
            [[ $ch == 'S' ]] && shelters+=($((y * width + x)))
        done
    done
    local c
    for c in "${!open[@]}"; do
        zob[$c]=$(((RANDOM << 45) ^ (RANDOM << 30) ^ (RANDOM << 15) ^ RANDOM))
    done
}

# Breadth-first walking distance from every shelter: dist["<shelter>,<cell>"].
# nearest[cell] is the distance to the closest shelter.
measure_distances() {
    local s c n d head
    local -a queue
    nearest=()
    for s in "${!shelters[@]}"; do
        queue=("${shelters[s]}")
        dist[$s,${shelters[s]}]=0
        for ((head = 0; head < ${#queue[@]}; head++)); do
            c=${queue[head]}
            d=${dist[$s,$c]:-999999}
            if [[ -z ${nearest[$c]:-} ]] || ((d < nearest[$c])); then nearest[$c]=$d; fi
            for n in $((c - width)) $((c + width)) $((c - 1)) $((c + 1)); do
                if [[ -n ${open[$n]:-} && -z ${dist[$s,$n]:-} ]]; then
                    dist[$s,$n]=$((d + 1))
                    queue+=("$n")
                fi
            done
        done
    done
}

# Cheapest assignment of robots to distinct shelters (DP over shelter subsets).
individual_cost() {
    local r mask s key total
    local -A best=([0]=0) next
    for r in "${robots[@]}"; do
        next=()
        for mask in "${!best[@]}"; do
            for s in "${!shelters[@]}"; do
                ((mask >> s & 1)) || [[ -z ${dist[$s,$r]:-} ]] && continue
                key=$((mask | 1 << s))
                total=$((best[$mask] + dist[$s,$r]))
                if [[ -z ${next[$key]:-} ]] || ((total < next[$key])); then next[$key]=$total; fi
            done
        done
        best=()
        for key in "${!next[@]}"; do best[$key]=${next[$key]}; done
    done
    COST=$((best[$(((1 << ${#shelters[@]}) - 1))]))
}

# Admissible estimate for a set of robot cells ($@) into H: the farthest any
# robot is from a shelter, or any shelter from its closest robot.
heuristic() {
    local c s m d
    H=0
    for c; do
        ((nearest[$c] > H)) && H=${nearest[$c]}
    done
    for s in "${!shelters[@]}"; do
        m=999999
        for c; do
            d=${dist[$s,$c]:-999999}
            ((d < m)) && m=$d
        done
        ((m > H)) && H=$m
    done
}

# A* over robot positions; a bucket queue indexed by f = g + h. States are
# identified by the sum of per-cell random values, so robot order is irrelevant.
broadcast_cost() {
    local -A best=() expanded=() states=() bucket=() occupied
    local f g key entry c n off nkey ng nf
    local -a state moved
    local start_key=0
    for c in "${robots[@]}"; do start_key=$((start_key + zob[$c])); done
    best[$start_key]=0
    states[$start_key]="${robots[*]}"
    heuristic "${robots[@]}"
    bucket[$H]=$start_key
    for ((f = H; ; f++)); do
        while [[ -n ${bucket[$f]:-} ]]; do
            entry=${bucket[$f]}
            bucket[$f]=
            for key in $entry; do
                g=${best[$key]}
                [[ -n ${expanded[$key]:-} ]] && ((expanded[$key] <= g)) && continue
                expanded[$key]=$g
                if ((g == f)); then COST=$g; return; fi
                state=(${states[$key]})
                occupied=()
                for c in "${state[@]}"; do occupied[$c]=1; done
                for off in "${offsets[@]}"; do
                    moved=()
                    nkey=$key
                    for c in "${state[@]}"; do
                        n=$((c + off))
                        if [[ -n ${open[$n]:-} && -z ${occupied[$n]:-} ]]; then
                            nkey=$((nkey - zob[$c] + zob[$n]))
                            moved+=("$n")
                        else
                            moved+=("$c")
                        fi
                    done
                    ng=$((g + 1))
                    if [[ -z ${best[$nkey]:-} ]] || ((ng < best[$nkey])); then
                        best[$nkey]=$ng
                        states[$nkey]="${moved[*]}"
                        heuristic "${moved[@]}"
                        nf=$((ng + H))
                        bucket[$nf]+=" $nkey"
                    fi
                done
            done
        done
    done
}

solve_region() {
    load_region "$@"
    measure_distances
    individual_cost
    part1=$((part1 * COST))
    broadcast_cost
    part2=$((part2 * COST))
}

part1=1
part2=1
block=()
while IFS= read -r line || [[ -n $line ]]; do
    if [[ -n $line ]]; then
        block+=("$line")
    elif ((${#block[@]})); then
        solve_region "${block[@]}"
        block=()
    fi
done <"$input_file"
((${#block[@]})) && solve_region "${block[@]}"

echo "Part 1: $part1"
echo "Part 2: $part2"
