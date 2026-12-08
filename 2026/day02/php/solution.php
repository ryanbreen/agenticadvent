#!/usr/bin/env php
<?php

declare(strict_types=1);

const COLORS = 'roygbv';
const CYCLE = 6;

/** Distance from waypoint $from to the next waypoint of color $to (1..6). */
function distance(int $from, int $to): int
{
    return (($to - $from + CYCLE - 1) % CYCLE) + 1;
}

/** @return int[] color indexes of the program */
function parseProgram(string $text): array
{
    return array_map(
        fn(string $c): int => strpos(COLORS, $c),
        str_split(preg_replace('/[^roygbv]/', '', $text))
    );
}

function part1(array $program): int
{
    $position = 0;
    $total = 0;
    foreach ($program as $color) {
        $total += distance($position, $color);
        $position = $color;
    }
    return $total;
}

function part2(array $program): int
{
    $remaining = array_fill(0, CYCLE, 0);
    foreach ($program as $color) {
        $remaining[$color]++;
    }

    $position = 0;
    $total = 0;
    foreach ($program as $_) {
        // Furthest first: distance 6 is the current color, then the previous one, and so on.
        for ($step = CYCLE; $step >= 1; $step--) {
            $color = ($position + $step) % CYCLE;
            if ($remaining[$color] > 0) {
                $remaining[$color]--;
                $total += $step;
                $position = $color;
                break;
            }
        }
    }
    return $total;
}

$program = parseProgram(file_get_contents(__DIR__ . '/../input.txt'));

echo 'Part 1: ' . part1($program) . PHP_EOL;
echo 'Part 2: ' . part2($program) . PHP_EOL;
