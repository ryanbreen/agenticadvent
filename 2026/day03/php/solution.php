#!/usr/bin/env php
<?php
declare(strict_types=1);

// Run: php solution.php

/** @return array{0: int, 1: int} [axis-aligned squares, all squares] */
function countSquares(array $rows): array
{
    $height = count($rows);
    $width = strlen($rows[0]);
    $trees = [];
    foreach ($rows as $y => $row) {
        for ($x = 0; $x < $width; $x++) {
            if ($row[$x] === '#') {
                $trees[] = [$x, $y];
            }
        }
    }

    $isTree = static fn (int $x, int $y): bool =>
        $x >= 0 && $x < $width && $y >= 0 && $y < $height && $rows[$y][$x] === '#';

    // Every square has exactly one directed edge (a, b) with a > 0, b >= 0
    // when walked counter-clockwise, so each is counted exactly once.
    $aligned = 0;
    $total = 0;
    foreach ($trees as [$px, $py]) {
        foreach ($trees as [$qx, $qy]) {
            $a = $qx - $px;
            $b = $qy - $py;
            if ($a <= 0 || $b < 0) {
                continue;
            }
            if ($isTree($qx - $b, $qy + $a) && $isTree($px - $b, $py + $a)) {
                $total++;
                if ($b === 0) {
                    $aligned++;
                }
            }
        }
    }

    return [$aligned, $total];
}

$rows = file(__DIR__ . '/../input.txt', FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES);
[$part1, $part2] = countSquares($rows);

echo "Part 1: $part1\n";
echo "Part 2: $part2\n";
