#!/bin/bash

input_file="../input.txt"

# Print the shortest repeating instruction sequence length for a barcode,
# where '?' matches any color.
# The result is left in REPLY to avoid a subshell per call.
min_instructions() {
    local s=$1 len=${#1} i c p r ok
    local -a idx=() col=() seen

    for ((i = 0; i < len; i++)); do
        c=${s:i:1}
        if [[ $c != '?' ]]; then
            idx+=("$i")
            col+=("$c")
        fi
    done

    for ((p = 1; p < len; p++)); do
        seen=()
        ok=1
        for i in "${!idx[@]}"; do
            r=$(( idx[i] % p ))
            if [[ -z ${seen[r]} ]]; then
                seen[r]=${col[i]}
            elif [[ ${seen[r]} != "${col[i]}" ]]; then
                ok=0
                break
            fi
        done
        if (( ok )); then
            REPLY=$p
            return
        fi
    done
    REPLY=$len
}

part1=0
all=""
while IFS= read -r line || [[ -n $line ]]; do
    [[ -z $line ]] && continue
    all+=$line
    min_instructions "$line"; part1=$(( part1 + REPLY ))
done < "$input_file"

echo "Part 1: $part1"
min_instructions "$all"
echo "Part 2: $REPLY"
