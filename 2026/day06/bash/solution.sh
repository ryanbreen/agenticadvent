#!/bin/bash

input_file="../input.txt"

declare -a adj
max=0

# Build the undirected adjacency lists (space-padded so membership is a glob test).
while IFS= read -r line; do
    [[ -z "$line" ]] && continue
    a=${line%%-*}
    IFS=, read -ra targets <<< "${line#*-}"
    for b in "${targets[@]}"; do
        [[ "${adj[a]}" == *" $b "* ]] || adj[a]+=" $b "
        [[ "${adj[b]}" == *" $a "* ]] || adj[b]+=" $a "
        (( a > max )) && max=$a
        (( b > max )) && max=$b
    done
done < "$input_file"

# BFS from $1 into the global array dist (-1 = unreachable); sets far to a farthest node.
bfs() {
    local queue=("$1") head=0 node next
    dist=()
    for ((i = 0; i <= max; i++)); do dist[i]=-1; done
    dist[$1]=0
    far=$1
    while (( head < ${#queue[@]} )); do
        node=${queue[head++]}
        far=$node
        for next in ${adj[node]}; do
            if (( dist[next] < 0 )); then
                dist[next]=$(( dist[node] + 1 ))
                queue+=("$next")
            fi
        done
    done
}

# Corners are the lights with exactly two wires.
corners=()
for ((i = 1; i <= max; i++)); do
    set -- ${adj[i]}
    (( $# == 2 )) && corners+=("$i")
done

# Frame: origin at corner A, x axis toward corner B (adjacent corner), y toward the other.
a=${corners[0]}
bfs "$a"
distA=("${dist[@]}")
n=$(( distA[far] / 2 + 1 ))
for c in "${corners[@]:1}"; do
    (( distA[c] == n - 1 )) && { b=$c; break; }
done
bfs "$b"
distB=("${dist[@]}")

# From d_A = x + y and d_B = (n-1-x) + y.
coord() {
    local id=$1
    cx=$(( (distA[id] - distB[id] + n - 1) / 2 ))
    cy=$(( (distA[id] + distB[id] - n + 1) / 2 ))
}

mid=$(( (n - 1) / 2 ))
center=""
for ((i = 1; i <= max; i++)); do
    [[ -n "${adj[i]}" ]] || continue
    coord "$i"
    (( cx == mid && cy == mid )) && { center=$i; break; }
done
echo "Part 1: $center"

# Part 2: find the swap/flip + translation that places lights 1, 2, 3 at their targets.
coord 1; x1=$cx; y1=$cy
coord 2; x2=$cx; y2=$cy
coord 3; x3=$cx; y3=$cy
coord 2026; xt=$cx; yt=$cy

tx=(47 29 56)
ty=(30 59 35)
px=("$x1" "$x2" "$x3")
py=("$y1" "$y2" "$y3")

answer=""
for swap in 0 1; do
    for sx in 1 -1; do
        for sy in 1 -1; do
            ok=1
            for k in 0 1 2; do
                if (( swap )); then u=${py[k]} v=${px[k]}; else u=${px[k]} v=${py[k]}; fi
                (( u *= sx, v *= sy ))
                if (( k == 0 )); then
                    ox=$(( tx[0] - u )) oy=$(( ty[0] - v ))
                elif (( u + ox != tx[k] || v + oy != ty[k] )); then
                    ok=0; break
                fi
            done
            (( ok )) || continue
            if (( swap )); then u=$yt v=$xt; else u=$xt v=$yt; fi
            answer="$(( u * sx + ox )),$(( v * sy + oy ))"
            break 3
        done
    done
done
echo "Part 2: $answer"
