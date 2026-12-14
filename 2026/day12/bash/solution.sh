#!/usr/bin/env bash
# Day 12: Unfathomable Workshop
#
# Every room only connects its four centre doors (N, S, W, E) to one another,
# at every recursion level. So a level-k room is summarised by a 4x4 matrix of
# door-to-door distances, built by a shortest-path search over its 19x19 grid
# of level-(k-1) rooms. The answer is the W->E distance of the level-9 room T.

input_file="../input.txt"
readonly SIZE=19 CENTER=9 LEVELS=9 START_ROOM=T
readonly N=0 S=1 W=2 E=3
readonly OPP=(1 0 3 2)
readonly DI=(-1 1 0 0)
readonly DJ=(0 0 -1 1)

declare -A rec      # rec["T,row"]: recursive map row of room T
declare -A mun      # mun["T,row"]: mundane map row of room T
declare -A dist     # dist["T,a,b"]: steps from door a to door b of a room (absent = unreachable)
declare -a names

parse() {
    local line name block=0 row=0
    while IFS= read -r line; do
        if [[ $line =~ ^Room\ \"(.)\":$ ]]; then
            name=${BASH_REMATCH[1]}
            names+=("$name")
            block=0 row=0
        elif [[ -z $line ]]; then
            if ((row > 0)); then block=$((block + 1)); row=0; fi
        elif [[ -n $name ]]; then
            if ((block == 0)); then rec["$name,$row"]=$line; else mun["$name,$row"]=$line; fi
            row=$((row + 1))
        fi
    done < "$input_file"
}

# BFS inside the mundane map of room $1 from the given door cell; fills dist
# for door $2 towards the other doors.
mundane_distances() {
    local name=$1 a=$2 r c nr nc d k head=0 tail=0
    local -a queue seen
    local -a door_r=(0 $((SIZE - 1)) $CENTER $CENTER)
    local -a door_c=($CENTER $CENTER 0 $((SIZE - 1)))
    r=${door_r[a]} c=${door_c[a]}
    seen[r * SIZE + c]=0
    queue[tail++]=$((r * SIZE + c))
    while ((head < tail)); do
        d=${queue[head++]}
        r=$((d / SIZE)) c=$((d % SIZE))
        for k in 0 1 2 3; do
            nr=$((r + DI[k])) nc=$((c + DJ[k]))
            ((nr < 0 || nr >= SIZE || nc < 0 || nc >= SIZE)) && continue
            [[ ${mun["$name,$nr"]:nc:1} == . ]] || continue
            [[ -n ${seen[nr * SIZE + nc]} ]] && continue
            seen[nr * SIZE + nc]=$((seen[r * SIZE + c] + 1))
            queue[tail++]=$((nr * SIZE + nc))
        done
    done
    local b
    for b in 0 1 2 3; do
        ((a == b)) && continue
        d=${seen[door_r[b] * SIZE + door_c[b]]}
        [[ -n $d ]] && dist["$name,$a,$b"]=$d
    done
}

# Build the level-k distances of every room from level k-1 (prev_dist).
expand() {
    local -n prev=$1
    local name a b i j id u t k w ni nj nd head tail
    local -A next
    local -a cell edges queue best queued
    for name in "${names[@]}"; do
        for ((i = 0; i < SIZE; i++)); do
            for ((j = 0; j < SIZE; j++)); do
                cell[i * SIZE + j]=${rec["$name,$i"]:j:1}
            done
        done
        for a in $N $S $W $E; do
            # Label-correcting shortest-path search from boundary door a.
            best=() queued=() queue=() head=0 tail=0
            case $a in
                "$N") u=$((CENTER * 4 + N)) ;;
                "$S") u=$(((SIZE - 1) * SIZE * 4 + CENTER * 4 + S)) ;;
                "$W") u=$((CENTER * SIZE * 4 + W)) ;;
                "$E") u=$((CENTER * SIZE * 4 + (SIZE - 1) * 4 + E)) ;;
            esac
            best[u]=0
            queue[tail++]=$u
            while ((head < tail)); do
                u=${queue[head++]}
                queued[u]=
                id=$((u / 4)) k=$((u % 4))
                i=$((id / SIZE)) j=$((id % SIZE))
                t=${cell[id]}
                nd=${best[u]}
                for b in 0 1 2 3; do
                    w=${prev["$t,$k,$b"]}
                    [[ -z $w ]] && continue
                    v=$((id * 4 + b))
                    if [[ -z ${best[v]} ]] || ((nd + w < best[v])); then
                        best[v]=$((nd + w))
                        [[ -z ${queued[v]} ]] && { queued[v]=1; queue[tail++]=$v; }
                    fi
                done
                ni=$((i + DI[k])) nj=$((j + DJ[k]))
                if ((ni >= 0 && ni < SIZE && nj >= 0 && nj < SIZE)); then
                    v=$(((ni * SIZE + nj) * 4 + OPP[k]))
                    if [[ -z ${best[v]} ]] || ((nd + 1 < best[v])); then
                        best[v]=$((nd + 1))
                        [[ -z ${queued[v]} ]] && { queued[v]=1; queue[tail++]=$v; }
                    fi
                fi
            done
            for b in $N $S $W $E; do
                ((a == b)) && continue
                case $b in
                    "$N") v=$((CENTER * 4 + N)) ;;
                    "$S") v=$(((SIZE - 1) * SIZE * 4 + CENTER * 4 + S)) ;;
                    "$W") v=$((CENTER * SIZE * 4 + W)) ;;
                    "$E") v=$((CENTER * SIZE * 4 + (SIZE - 1) * 4 + E)) ;;
                esac
                [[ -n ${best[v]} ]] && next["$name,$a,$b"]=${best[v]}
            done
        done
    done
    prev=()
    for k in "${!next[@]}"; do prev[$k]=${next[$k]}; done
}

part1() {
    parse
    local name a
    for name in "${names[@]}"; do
        for a in $N $S $W $E; do mundane_distances "$name" "$a"; done
    done
    local level
    for ((level = 1; level <= LEVELS; level++)); do expand dist; done
    echo "${dist["$START_ROOM,$W,$E"]}"
}

part2() {
    echo 0
}

echo "Part 1: $(part1)"
echo "Part 2: $(part2)"
