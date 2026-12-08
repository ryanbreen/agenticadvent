#!/usr/bin/env php
<?php
declare(strict_types=1);

// Shortest period p such that every position i with the same i % p agrees on its known color.
function shortestPeriod(string $barcode): int
{
    $length = strlen($barcode);
    for ($period = 1; $period < $length; $period++) {
        $slots = array_fill(0, $period, '?');
        for ($i = 0; $i < $length; $i++) {
            $color = $barcode[$i];
            if ($color === '?') {
                continue;
            }
            $slot = $i % $period;
            if ($slots[$slot] === '?') {
                $slots[$slot] = $color;
            } elseif ($slots[$slot] !== $color) {
                continue 2;
            }
        }
        return $period;
    }
    return max($length, 1);
}

$lines = file(__DIR__ . '/../input.txt', FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES);

$part1 = array_sum(array_map(shortestPeriod(...), $lines));
$part2 = shortestPeriod(implode('', $lines));

echo "Part 1: $part1\n";
echo "Part 2: $part2\n";
