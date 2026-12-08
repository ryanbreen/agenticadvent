#!/usr/bin/env php
<?php
declare(strict_types=1);

// Run: php solution.php

const PART2_OFFSET = 100_000_000_000_000;

function parseInput(string $text): array
{
    preg_match('/Seed:\s*(\w+)\s+Password start:\s*(\d+)\s+Password length:\s*(\d+)/', $text, $m)
        or throw new RuntimeException('Unrecognised input');

    return [$m[1], (int) $m[2], (int) $m[3]];
}

/**
 * Letter at 1-based position $pos of the infinitely extended string.
 *
 * After step N the length is len(seed) + N(N+1)/2. Step N appends its block
 * reversed, so the k-th appended letter equals the letter at position 2N-k.
 * Each lookup therefore maps to a strictly smaller position until it lands
 * inside the seed.
 */
function letterAt(string $seed, int $pos): string
{
    $seedLen = strlen($seed);

    while ($pos > $seedLen) {
        // Smallest step N whose resulting length reaches $pos.
        $target = $pos - $seedLen;
        $step = (int) ((sqrt(8 * $target + 1) - 1) / 2);
        while ($step * ($step + 1) / 2 < $target) {
            $step++;
        }
        while ($step > 1 && ($step - 1) * $step / 2 >= $target) {
            $step--;
        }

        $offset = $target - ($step - 1) * $step / 2; // 1..$step within this step's block
        $pos = 2 * $step - $offset;
    }

    return $seed[$pos - 1];
}

function password(string $seed, int $start, int $length): string
{
    $out = '';
    for ($i = 0; $i < $length; $i++) {
        $out .= letterAt($seed, $start + $i);
    }

    return $out;
}

[$seed, $start, $length] = parseInput(file_get_contents(__DIR__ . '/../input.txt'));

echo 'Part 1: ', password($seed, $start, $length), PHP_EOL;
echo 'Part 2: ', password($seed, $start + PART2_OFFSET, $length), PHP_EOL;
