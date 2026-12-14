#!/bin/bash
# Day 9: Peaceful Parlor
#
# Every open tile has four edges (up/right/down/left) that are on, off or
# unknown. A tile needs exactly two edges on, and the finished board must be a
# single loop. Propagation fixes forced edges; depth-first search does the rest.
# Failures are signalled with a non-zero return status.

input_file="../input.txt"

UNKNOWN=-1
declare -A mask_of=(['|']=5 ['-']=10 ['F']=6 ['7']=12 ['L']=3 ['J']=9)
declare -A cost_of=([5]=2 [10]=3 [6]=5 [12]=7 [3]=11 [9]=13)

# The grid is padded with a border of obstructions so every open tile has four
# neighbouring cells. Directions: 0 up, 1 right, 2 down, 3 left.
declare -a cell es on_cnt unk_cnt far pend candidates undecided
declare -a t_kind t_a t_b t_fa t_fb t_closing
declare -a offset
declare -i width stride height tiles edges_on tl pn answer

# Joining the ends of two paths; returns 1 if that closes a loop too early.
join_paths() {
    local u=$1 v=$2
    local a=${far[u]} b=${far[v]}
    local closing=$((a == v))
    t_kind[tl]=1 t_a[tl]=$a t_b[tl]=$b t_fa[tl]=${far[a]} t_fb[tl]=${far[b]} t_closing[tl]=$closing
    ((tl++))
    ((edges_on++))
    if ((closing)); then
        ((edges_on == tiles))
        return
    fi
    far[a]=$b
    far[b]=$a
}

set_edge() {
    local i=$1 d=$2 value=$3
    local current=${es[4 * i + d]}
    ((current == value)) && return 0
    ((current != UNKNOWN)) && return 1
    local j=$((i + offset[d])) back=$(((d + 2) & 3))
    es[4 * i + d]=$value
    es[4 * j + back]=$value
    ((unk_cnt[i]--, unk_cnt[j]--))
    t_kind[tl]=0 t_a[tl]=$i t_b[tl]=$d
    ((tl++))
    pend[pn++]=$i
    pend[pn++]=$j
    if ((value == 1)); then
        ((on_cnt[i]++, on_cnt[j]++))
        join_paths "$i" "$j"
        return
    fi
    return 0
}

undo_to() {
    local mark=$1 x y
    pn=0
    while ((tl > mark)); do
        ((tl--))
        x=${t_a[tl]} y=${t_b[tl]}
        if ((t_kind[tl] == 0)); then
            local j=$((x + offset[y])) back=$(((y + 2) & 3))
            if ((es[4 * x + y] == 1)); then
                ((on_cnt[x]--, on_cnt[j]--))
            fi
            es[4 * x + y]=$UNKNOWN
            es[4 * j + back]=$UNKNOWN
            ((unk_cnt[x]++, unk_cnt[j]++))
        else
            ((edges_on--))
            if ((!t_closing[tl])); then
                far[x]=${t_fa[tl]}
                far[y]=${t_fb[tl]}
            fi
        fi
    done
}

propagate() {
    local i on unk d value
    while ((pn > 0)); do
        i=${pend[--pn]}
        on=${on_cnt[i]}
        unk=${unk_cnt[i]}
        ((on > 2 || on + unk < 2)) && return 1
        if ((unk > 0 && (on == 2 || on + unk == 2))); then
            value=$((on == 2 ? 0 : 1))
            for d in 0 1 2 3; do
                if ((es[4 * i + d] == UNKNOWN)); then
                    set_edge "$i" "$d" "$value" || return 1
                fi
            done
        fi
    done
    return 0
}

load_board() {
    local line r c i
    local -a rows
    mapfile -t rows <"$input_file"
    height=${#rows[@]}
    stride=$((${#rows[0]} + 2))
    width=$((stride - 2))
    offset=(-$stride 1 $stride -1)
    for ((i = 0; i < stride * (height + 2); i++)); do
        cell[i]='#'
    done
    for ((r = 0; r < height; r++)); do
        line=${rows[r]}
        for ((c = 0; c < width; c++)); do
            cell[(r + 1) * stride + c + 1]=${line:c:1}
        done
    done
}

# Initial edge state: open to every open neighbour, closed against obstructions.
init_edges() {
    local i d
    for ((i = 0; i < ${#cell[@]}; i++)); do
        far[i]=$i
        on_cnt[i]=0
        unk_cnt[i]=0
        [[ ${cell[i]} == '#' ]] && continue
        ((tiles++))
        candidates+=("$i")
        for d in 0 1 2 3; do
            if [[ ${cell[i + offset[d]]} == '#' ]]; then
                es[4 * i + d]=0
            else
                es[4 * i + d]=$UNKNOWN
                ((unk_cnt[i]++))
            fi
        done
    done
}

seed() {
    local i d mask
    for i in "${candidates[@]}"; do
        mask=${mask_of[${cell[i]}]}
        if [[ -n $mask ]]; then
            for d in 0 1 2 3; do
                set_edge "$i" "$d" $(((mask >> d) & 1)) || return 1
            done
        fi
        pend[pn++]=$i
    done
    propagate || return 1
    for i in "${candidates[@]}"; do
        ((unk_cnt[i] > 0)) && undecided+=("$i")
    done
    return 0
}

# Total print time of every tile that has exactly two edges on.
total() {
    local i d mask=0 sum=0
    for i in "${candidates[@]}"; do
        ((on_cnt[i] == 2)) || continue
        mask=0
        for d in 0 1 2 3; do
            ((es[4 * i + d] == 1)) && ((mask |= 1 << d))
        done
        sum=$((sum + cost_of[$mask] * (1 + i / stride - 1 + 1000 * (i % stride - 1))))
    done
    echo "$sum"
}

# Search over undecided tiles in reading order. Tiles before position $1 are
# fully decided, so each level resumes the scan where its caller stopped.
solve() {
    local pos=$1 i d value mark
    while ((pos < ${#undecided[@]} && unk_cnt[undecided[pos]] == 0)); do
        ((pos++))
    done
    if ((pos == ${#undecided[@]})); then
        ((edges_on == tiles)) || return 1
        answer=$(total)
        return 0
    fi
    i=${undecided[pos]}
    for d in 0 1 2 3; do
        ((es[4 * i + d] == UNKNOWN)) && break
    done
    for value in 1 0; do
        mark=$tl
        if set_edge "$i" "$d" "$value" && propagate && solve "$pos"; then
            return 0
        fi
        undo_to "$mark"
    done
    return 1
}

load_board
init_edges
seed
echo "Part 1: $(total)"
solve 0
echo "Part 2: $answer"
