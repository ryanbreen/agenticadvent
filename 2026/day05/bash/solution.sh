#!/bin/bash

read -r -a buttons < ../input.txt

# press BUTTON VALUE -> sets $result to the new value
press() {
    local b=${1//[\[\]]/} v=$2 s
    case $b in
        \**)   result=$(( v * ${b:1} )) ;;
        /*)    result=$(( v / ${b:1} )) ;;
        *-\>*) s=${v//${b%->*}/${b#*->}}; result=$(( 10#$s )) ;;
        oct)   printf -v result '%o' "$v" ;;
        bksp)  s=${v%?}; result=${s:-0} ;;
        *)     (( v == 0 )) && result=$b || result=$v$b ;;
    esac
}

# Part 1: everything reachable in at most three presses
seen=([0]=1)
frontier=(0)
for _ in 1 2 3; do
    next=()
    for v in "${frontier[@]}"; do
        for b in "${buttons[@]}"; do
            press "$b" "$v"
            [[ -n ${seen[$result]} ]] && continue
            seen[$result]=1
            next+=("$result")
        done
    done
    frontier=("${next[@]}")
done
part1=0
for v in "${!seen[@]}"; do (( part1 += v )); done

# Part 2: breadth-first search; a press that would exceed four digits does nothing
seen2=([0]=1)
queue=(0)
part2=0
for (( head = 0; head < ${#queue[@]}; head++ )); do
    v=${queue[head]}
    (( part2 += v ))
    for b in "${buttons[@]}"; do
        press "$b" "$v"
        (( ${#result} > 4 )) && continue
        [[ -n ${seen2[$result]} ]] && continue
        seen2[$result]=1
        queue+=("$result")
    done
done

echo "Part 1: $part1"
echo "Part 2: $part2"
