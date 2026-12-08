#!/usr/bin/env bash
#
# Every instruction is a linear equation over the coordinates, one axis at a time:
#   X is at a,b        ->  X = a
#   Y is dx,dy from X  ->  Y - X = dx
#   Z is between X, Y  ->  2Z - X - Y = 0
# Some locations are only pinned down by combining several equations (and
# duplicate definitions), so equations are solved by elimination: an equation
# with one unknown root fixes it; one with two merges them into a single
# affine family  value(v) = mul * value(parent) + off  (a union-find).
# Fixed point: values are scaled by 2^16 and multipliers by 2^10, which keeps
# every intermediate result exact.

input_file="../input.txt"

declare -a eq_coefs eq_names eq_k
at_re='^([A-Z]+) is at (-?[0-9]+),(-?[0-9]+)$'
from_re='^([A-Z]+) is ([-+][0-9]+),([-+][0-9]+) from ([A-Z]+)$'
between_re='^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$'

while IFS= read -r line; do
    if [[ $line =~ $at_re ]]; then
        eq_coefs+=("1")
        eq_names+=("${BASH_REMATCH[1]}")
        eq_k+=("${BASH_REMATCH[2]} ${BASH_REMATCH[3]}")
    elif [[ $line =~ $from_re ]]; then
        eq_coefs+=("1 -1")
        eq_names+=("${BASH_REMATCH[1]} ${BASH_REMATCH[4]}")
        eq_k+=("$(( ${BASH_REMATCH[2]} )) $(( ${BASH_REMATCH[3]} ))")
    elif [[ $line =~ $between_re ]]; then
        eq_coefs+=("2 -1 -1")
        eq_names+=("${BASH_REMATCH[1]} ${BASH_REMATCH[2]} ${BASH_REMATCH[3]}")
        eq_k+=("0 0")
    fi
done < "$input_file"

declare -A par mul off known

# find V: sets FR (root) and FM, FO so that value(V) = FM/1024 * value(FR) + FO.
find() {
    local v=$1
    if [[ -z ${par[$v]} ]]; then
        FR=$v FM=1024 FO=0
        return
    fi
    find "${par[$v]}"
    off[$v]=$(( off[$v] + ((mul[$v] * FO) >> 10) ))
    mul[$v]=$(( (mul[$v] * FM) >> 10 ))
    par[$v]=$FR
    FM=${mul[$v]} FO=${off[$v]}
}

# Reduce the equations on one axis (0 = x, 1 = y) until nothing changes.
solve_axis() {
    local axis=$1 progress=1 i
    local -a pending=("${!eq_names[@]}") next
    par=() mul=() off=() known=()

    while (( progress )); do
        progress=0
        next=()
        for i in "${pending[@]}"; do
            local -a coefs names ks
            local -A terms=()
            read -ra coefs <<< "${eq_coefs[i]}"
            read -ra names <<< "${eq_names[i]}"
            read -ra ks <<< "${eq_k[i]}"
            local k=$(( ks[axis] << 16 )) j c

            for j in "${!names[@]}"; do
                c=${coefs[j]}
                find "${names[j]}"
                if [[ -n ${known[$FR]} ]]; then
                    (( k -= c * (((FM * known[$FR]) >> 10) + FO) ))
                else
                    (( k -= c * FO ))
                    (( terms[$FR] += c * FM ))
                fi
            done

            local roots=() r
            for r in "${!terms[@]}"; do
                (( terms[$r] != 0 )) && roots+=("$r")
            done

            case ${#roots[@]} in
                0) ;;
                1) known[${roots[0]}]=$(( (k << 10) / terms[${roots[0]}] ))
                   progress=1 ;;
                2) local r1=${roots[0]} r2=${roots[1]}
                   par[$r2]=$r1
                   mul[$r2]=$(( -(terms[$r1] << 10) / terms[$r2] ))
                   off[$r2]=$(( (k << 10) / terms[$r2] ))
                   progress=1 ;;
                *) next+=("$i") ;;
            esac
        done
        pending=("${next[@]}")
    done
}

# Coordinate of a location on the solved axis, in whole units.
coordinate() {
    find "$1"
    echo $(( (((FM * known[$FR]) >> 10) + FO) >> 16 ))
}

solve_axis 0
part1_x=$(coordinate SHOVEL)
part2_x=$(coordinate X)
solve_axis 1
part1_y=$(coordinate SHOVEL)
part2_y=$(coordinate X)

echo "Part 1: $part1_x,$part1_y"
echo "Part 2: $part2_x,$part2_y"
