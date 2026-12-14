#!/usr/bin/env bash
# Day 11: Sprawling Warehouse
# Part 1 runs the program forward; part 2 runs it backward over a set of
# disjoint integer intervals, undoing one instruction at a time.

input_file="../input.txt"
re='^acc = (acc \+ (-?[0-9]+)|(-?[0-9]+) - acc)( if acc ([<>]) (-?[0-9]+))?$'

ops=() xs=() cmps=() ys=()
while IFS= read -r line; do
    [[ $line =~ $re ]] || continue
    if [[ -n ${BASH_REMATCH[2]} ]]; then
        ops+=(add) xs+=("${BASH_REMATCH[2]}")
    else
        ops+=(sub) xs+=("${BASH_REMATCH[3]}")
    fi
    cmps+=("${BASH_REMATCH[5]}") ys+=("${BASH_REMATCH[6]}")
done < "$input_file"
n=${#ops[@]}

acc=2026
for ((i = 0; i < n; i++)); do
    case "${cmps[i]}" in
        '<') ((acc < ys[i])) || continue ;;
        '>') ((acc > ys[i])) || continue ;;
    esac
    if [[ ${ops[i]} == add ]]; then
        ((acc += xs[i]))
    else
        ((acc = xs[i] - acc))
    fi
done
echo "Part 1: $acc"

# Part 2 runs the program backward over a sorted list of disjoint intervals.
# Undoing an instruction yields two sorted lists: values that ran it (A) and
# values that skipped it (B). They never overlap, so a merge that also
# coalesces touching intervals keeps the list small.
lo=(2026) hi=(2026)
for ((i = n - 1; i >= 0; i--)); do
    x=${xs[i]} y=${ys[i]} cmp=${cmps[i]} op=${ops[i]}
    alo=() ahi=() blo=() bhi=()
    for j in "${!lo[@]}"; do
        l=${lo[j]} h=${hi[j]}
        if [[ $op == add ]]; then
            ((tl = l - x, th = h - x))
        else
            ((tl = x - h, th = x - l))
        fi
        case "$cmp" in
            '<')
                ((th = th < y - 1 ? th : y - 1, nl = l > y ? l : y, nh = h))
                ;;
            '>')
                ((tl = tl > y + 1 ? tl : y + 1, nl = l, nh = h < y ? h : y))
                ;;
            *)
                ((nl = 1, nh = 0))
                ;;
        esac
        ((tl <= th)) && { alo+=("$tl"); ahi+=("$th"); }
        ((nl <= nh)) && { blo+=("$nl"); bhi+=("$nh"); }
    done
    if [[ $op == sub ]]; then
        rlo=() rhi=()
        for ((j = ${#alo[@]} - 1; j >= 0; j--)); do rlo+=("${alo[j]}") rhi+=("${ahi[j]}"); done
        alo=("${rlo[@]}") ahi=("${rhi[@]}")
    fi

    lo=() hi=()
    na=${#alo[@]} nb=${#blo[@]} p=0 q=0 last=0
    while ((p < na || q < nb)); do
        if ((q >= nb || (p < na && alo[p] < blo[q]))); then
            l=${alo[p]} h=${ahi[p]}
            ((p++))
        else
            l=${blo[q]} h=${bhi[q]}
            ((q++))
        fi
        if ((${#lo[@]} > 0)) && ((l <= hi[last] + 1)); then
            ((h > hi[last])) && hi[last]=$h
        else
            lo+=("$l") hi+=("$h")
            ((last = ${#lo[@]} - 1))
        fi
    done
done

total=0
for j in "${!lo[@]}"; do
    ((total += hi[j] - lo[j] + 1))
done
echo "Part 2: $total"
