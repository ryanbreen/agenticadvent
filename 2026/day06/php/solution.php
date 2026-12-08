#!/usr/bin/env php
<?php
declare(strict_types=1);

// Run: php solution.php

function parseGraph(string $text): array
{
    $adj = [];
    foreach (explode("\n", trim($text)) as $line) {
        [$id, $rest] = explode('-', trim($line), 2);
        $id = (int)$id;
        foreach (array_map('intval', explode(',', $rest)) as $other) {
            $adj[$id][$other] = true;
            $adj[$other][$id] = true;
        }
    }
    return array_map('array_keys', $adj);
}

function distancesFrom(array $adj, int $start): array
{
    $dist = [$start => 0];
    $queue = [$start];
    for ($i = 0; $i < count($queue); $i++) {
        $node = $queue[$i];
        foreach ($adj[$node] as $next) {
            if (!isset($dist[$next])) {
                $dist[$next] = $dist[$node] + 1;
                $queue[] = $next;
            }
        }
    }
    return $dist;
}

// Lay the grid out with a corner at (0,0); returns [id => [x, y]] and the side length.
function layout(array $adj): array
{
    $side = (int)round(sqrt(count($adj)));
    $corners = array_keys(array_filter($adj, fn($n) => count($n) === 2));
    $origin = $corners[0];
    $d0 = distancesFrom($adj, $origin);

    $neighbours = array_values(array_filter($corners, fn($c) => $d0[$c] === $side - 1));
    $d1 = distancesFrom($adj, $neighbours[0]);

    $coords = [];
    foreach ($d0 as $id => $a) {
        $y = intdiv($a + $d1[$id] - ($side - 1), 2);
        $coords[$id] = [$a - $y, $y];
    }
    return [$coords, $side];
}

function part1(array $coords, int $side): int
{
    $mid = intdiv($side, 2);
    foreach ($coords as $id => [$x, $y]) {
        if ($x === $mid && $y === $mid) {
            return $id;
        }
    }
    throw new RuntimeException('no centre light');
}

function part2(array $coords): string
{
    $targets = [1 => [47, 30], 2 => [29, 59], 3 => [56, 35]];
    [$x1, $y1] = $coords[1];

    foreach ([1, -1] as $sx) {
        foreach ([1, -1] as $sy) {
            foreach ([false, true] as $swap) {
                $map = function (array $p) use ($sx, $sy, $swap): array {
                    [$x, $y] = $swap ? [$p[1], $p[0]] : $p;
                    return [$sx * $x, $sy * $y];
                };
                [$mx, $my] = $map([$x1, $y1]);
                $ox = $targets[1][0] - $mx;
                $oy = $targets[1][1] - $my;
                $place = function (int $id) use ($coords, $map, $ox, $oy): array {
                    [$x, $y] = $map($coords[$id]);
                    return [$x + $ox, $y + $oy];
                };
                if ($place(2) === $targets[2] && $place(3) === $targets[3]) {
                    return implode(',', $place(2026));
                }
            }
        }
    }
    throw new RuntimeException('no orientation fits');
}

$adj = parseGraph(file_get_contents(__DIR__ . '/../input.txt'));
[$coords, $side] = layout($adj);

echo 'Part 1: ' . part1($coords, $side) . "\n";
echo 'Part 2: ' . part2($coords) . "\n";
