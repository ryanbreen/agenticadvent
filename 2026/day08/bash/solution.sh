#!/bin/bash

input_file="../input.txt"

# Length of the string after step n: seed length plus 1 + 2 + ... + n.
# (seed_len is set once the input is read)
length_after() {
    REPLY=$(( seed_len + $1 * ($1 + 1) / 2 ))
}

# Smallest step whose result contains 0-based index $1 (binary search).
# Helpers return through REPLY to avoid subshells.
step_for() {
    local pos=$1 lo=1 hi=300000000 mid
    while (( lo < hi )); do
        mid=$(( (lo + hi) / 2 ))
        length_after "$mid"
        if (( REPLY > pos )); then
            hi=$mid
        else
            lo=$(( mid + 1 ))
        fi
    done
    REPLY=$lo
}

# Letter at 0-based index $1 of the fully extended string. Each index in the
# part appended by step n maps back to an earlier index, so repeat until it
# lands inside the seed.
letter_at() {
    local pos=$1 n prev offset
    while (( pos >= seed_len )); do
        step_for "$pos"; n=$REPLY
        length_after $(( n - 1 )); prev=$REPLY
        offset=$(( pos - prev ))
        # Step n copied indices n-1 .. 2n-2 in reverse order.
        pos=$(( 2 * n - 2 - offset ))
    done
    REPLY=${seed:pos:1}
}

password() {
    local start=$1 word="" i
    for (( i = 0; i < length; i++ )); do
        letter_at $(( start - 1 + i ))
        word+=$REPLY
    done
    echo "$word"
}

while IFS=': ' read -r key value; do
    case $key in
        Seed) seed=$value ;;
        Password) read -r kind value2 <<< "$value"
                  case $kind in
                      start:) start=$value2 ;;
                      length:) length=$value2 ;;
                  esac ;;
    esac
done < "$input_file"
seed_len=${#seed}

echo "Part 1: $(password "$start")"
echo "Part 2: $(password $(( start + 100000000000000 )))"
