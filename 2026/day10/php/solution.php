#!/usr/bin/env php
<?php
// Run: php solution.php

declare(strict_types=1);

const DIRECTIONS = [[-1, 0], [1, 0], [0, -1], [0, 1]];

/** Parse the input into regions: grid rows plus robot and shelter cell indices. */
function parseRegions(string $text): array
{
    $regions = [];
    foreach (preg_split('/\R{2,}/', trim($text)) as $block) {
        $rows = preg_split('/\R/', trim($block));
        $width = strlen($rows[0]);
        $open = [];
        $robots = [];
        $shelters = [];
        foreach ($rows as $y => $row) {
            foreach (str_split($row) as $x => $ch) {
                $cell = $y * $width + $x;
                $open[$cell] = $ch !== '#';
                if ($ch === '@') {
                    $robots[] = $cell;
                } elseif ($ch === 'S') {
                    $shelters[] = $cell;
                }
            }
        }
        $regions[] = compact('open', 'width', 'robots', 'shelters');
    }
    return $regions;
}

/** Neighbour cell index per direction (or -1 for a wall), for every cell. */
function neighbours(array $open, int $width): array
{
    $result = [];
    foreach ($open as $cell => $isOpen) {
        if (!$isOpen) {
            continue;
        }
        [$y, $x] = [intdiv($cell, $width), $cell % $width];
        foreach (DIRECTIONS as $d => [$dy, $dx]) {
            $n = ($y + $dy) * $width + $x + $dx;
            $result[$cell][$d] = ($open[$n] ?? false) ? $n : -1;
        }
    }
    return $result;
}

/** Breadth-first walking distances from one cell. */
function distances(array $moves, int $from): array
{
    $dist = [$from => 0];
    $queue = [$from];
    for ($head = 0; $head < count($queue); $head++) {
        $cell = $queue[$head];
        foreach ($moves[$cell] as $n) {
            if ($n >= 0 && !isset($dist[$n])) {
                $dist[$n] = $dist[$cell] + 1;
                $queue[] = $n;
            }
        }
    }
    return $dist;
}

/** Cheapest assignment of robots to distinct shelters (bitmask DP). */
function individualCost(array $region): int
{
    $moves = neighbours($region['open'], $region['width']);
    $shelters = $region['shelters'];
    $best = [0 => 0];
    foreach ($region['robots'] as $robot) {
        $dist = distances($moves, $robot);
        $next = [];
        foreach ($best as $mask => $cost) {
            foreach ($shelters as $i => $shelter) {
                if (($mask >> $i & 1) || !isset($dist[$shelter])) {
                    continue;
                }
                $key = $mask | 1 << $i;
                $total = $cost + $dist[$shelter];
                if (!isset($next[$key]) || $total < $next[$key]) {
                    $next[$key] = $total;
                }
            }
        }
        $best = $next;
    }
    return min($best);
}

/**
 * Fewest broadcast instructions to get every robot onto a shelter at once.
 * A* over sorted robot positions; the heuristic is the farthest any robot is
 * from its nearest shelter, or any shelter from its nearest robot.
 */
function broadcastCost(array $region): int
{
    $moves = neighbours($region['open'], $region['width']);
    $isShelter = array_fill_keys($region['shelters'], true);
    $fromShelter = array_map(
        fn($s) => array_replace(array_fill_keys(array_keys($moves), PHP_INT_MAX >> 1), distances($moves, $s)),
        $region['shelters'],
    );
    $nearest = array_map(fn($cell) => min(array_column($fromShelter, $cell)), array_combine(array_keys($moves), array_keys($moves)));

    $heuristic = function (array $state) use ($nearest, $fromShelter): int {
        $h = 0;
        foreach ($state as $cell) {
            $h = max($h, $nearest[$cell]);
        }
        foreach ($fromShelter as $dist) {
            $h = max($h, min(array_map(fn($c) => $dist[$c], $state)));
        }
        return $h;
    };

    $start = $region['robots'];
    sort($start);
    $startKey = pack('v*', ...$start);
    $best = [$startKey => 0];
    $buckets = [$heuristic($start) => [$startKey]];
    for ($f = $heuristic($start); $buckets; $f++) {
        while (isset($buckets[$f]) && ($key = array_pop($buckets[$f])) !== null) {
            $g = $best[$key];
            $state = array_values(unpack('v*', $key));
            if (count(array_filter($state, fn($c) => isset($isShelter[$c]))) === count($state)) {
                return $g;
            }
            $occupied = array_flip($state);
            for ($d = 0; $d < 4; $d++) {
                $moved = [];
                foreach ($state as $cell) {
                    $n = $moves[$cell][$d];
                    $moved[] = $n >= 0 && !isset($occupied[$n]) ? $n : $cell;
                }
                sort($moved);
                $movedKey = pack('v*', ...$moved);
                if (!isset($best[$movedKey]) || $best[$movedKey] > $g + 1) {
                    $best[$movedKey] = $g + 1;
                    $buckets[$g + 1 + $heuristic($moved)][] = $movedKey;
                }
            }
        }
        unset($buckets[$f]);
    }
    return -1;
}

$regions = parseRegions(file_get_contents(__DIR__ . '/../input.txt'));
echo 'Part 1: ', array_product(array_map('individualCost', $regions)), "\n";
echo 'Part 2: ', array_product(array_map('broadcastCost', $regions)), "\n";
