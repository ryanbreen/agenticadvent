#!/usr/bin/env php
<?php
/**
 * Day 12: Unfathomable Workshop
 *
 * The map is a fractal of rooms, far too large to build. Every room opens
 * through the middle of each side, so a block of rooms (a room expanded
 * recursively some number of times) only ever connects to its surroundings
 * through its four side-centre doors. We therefore summarise each block by:
 *   - dist: shortest distances between its door nodes,
 *   - from: shortest distance from any start cell on its west column,
 *   - to:   shortest distance to any end cell on its east column,
 * and build a level-N block from the 19x19 blocks of level N-1 with Dijkstra
 * over the (tiny) graph of their door nodes. A node key is position * 4 + side.
 */

declare(strict_types=1);

const NORTH = 0;
const EAST = 1;
const SOUTH = 2;
const WEST = 3;

/** @return array<string, array{recursive: string[], mundane: string[]}> */
function parseRooms(string $text): array
{
    preg_match_all('/Room "(.)":\n\n(.*?)\n\n(.*?)\n\n/s', $text . "\n\n", $matches, PREG_SET_ORDER);
    $rooms = [];
    foreach ($matches as [, $name, $recursive, $mundane]) {
        $rooms[$name] = ['recursive' => explode("\n", $recursive), 'mundane' => explode("\n", $mundane)];
    }
    return $rooms;
}

/** Breadth-first distances (keyed by row * size + column) from the given source cells. */
function bfs(array $grid, array $sources): array
{
    $size = count($grid);
    $dist = [];
    foreach ($sources as $cell) {
        $dist[$cell] = 0;
    }
    $queue = $sources;
    for ($head = 0; $head < count($queue); $head++) {
        $cell = $queue[$head];
        [$row, $col] = [intdiv($cell, $size), $cell % $size];
        foreach ([[1, 0], [-1, 0], [0, 1], [0, -1]] as [$dr, $dc]) {
            [$r, $c] = [$row + $dr, $col + $dc];
            $next = $r * $size + $c;
            if ($r >= 0 && $r < $size && $c >= 0 && $c < $size && $grid[$r][$c] === '.' && !isset($dist[$next])) {
                $dist[$next] = $dist[$cell] + 1;
                $queue[] = $next;
            }
        }
    }
    return $dist;
}

/** Summary of a single room deployed in mundane mode. */
function roomBlock(array $grid): array
{
    $size = count($grid);
    $mid = intdiv($size, 2);
    $last = $size - 1;
    $doors = [NORTH => [0, $mid], EAST => [$mid, $last], SOUTH => [$last, $mid], WEST => [$mid, 0]];

    $block = ['dist' => [], 'from' => [], 'to' => []];
    foreach ($doors as $side => [$row, $col]) {
        $dist = bfs($grid, [$row * $size + $col]);
        foreach ($doors as $other => [$r, $c]) {
            if ($other !== $side && isset($dist[$r * $size + $c])) {
                $block['dist'][$side][$other] = $dist[$r * $size + $c];
            }
        }
        $west = array_filter(array_map(fn(int $r) => $dist[$r * $size] ?? null, range(0, $last)), 'is_int');
        $east = array_filter(array_map(fn(int $r) => $dist[$r * $size + $last] ?? null, range(0, $last)), 'is_int');
        if ($west && $side !== WEST) {
            $block['from'][$side] = min($west);
        }
        if ($east && $side !== EAST) {
            $block['to'][$side] = min($east);
        }
    }
    return $block;
}

/** Multi-source Dijkstra over an adjacency list of [node => [[neighbour, weight], ...]]. */
function dijkstra(array $adj, array $start): array
{
    $dist = $start;
    $queue = new SplPriorityQueue();
    $queue->setExtractFlags(SplPriorityQueue::EXTR_BOTH);
    foreach ($start as $node => $d) {
        $queue->insert($node, -$d);
    }
    while (!$queue->isEmpty()) {
        ['data' => $node, 'priority' => $priority] = $queue->extract();
        if (-$priority > $dist[$node]) {
            continue;
        }
        foreach ($adj[$node] ?? [] as [$next, $weight]) {
            $d = $dist[$node] + $weight;
            if ($d < ($dist[$next] ?? PHP_INT_MAX)) {
                $dist[$next] = $d;
                $queue->insert($next, -$d);
            }
        }
    }
    return $dist;
}

function nodeSet(array $block): array
{
    $nodes = [];
    foreach ($block['dist'] as $a => $row) {
        $nodes[$a] = true;
        foreach ($row as $b => $_) {
            $nodes[$b] = true;
        }
    }
    return $nodes + array_fill_keys(array_keys($block['from'] + $block['to']), true);
}

/** Summary of a room type expanded $level times (level 0 is a single room). */
function block(string $type, int $level, array $rooms, array &$memo): array
{
    if (isset($memo[$level][$type])) {
        return $memo[$level][$type];
    }
    if ($level === 0) {
        return $memo[0][$type] = roomBlock($rooms[$type]['mundane']);
    }

    $layout = $rooms[$type]['recursive'];
    $n = count($layout);
    $span = $n ** ($level - 1);
    $stride = 4 * $span;
    $id = fn(int $i, int $j, int $key): int => ($i * $n + $j) * $stride + $key;

    $adj = [];
    $outer = [];
    $starts = [];
    $ends = [];
    for ($i = 0; $i < $n; $i++) {
        for ($j = 0; $j < $n; $j++) {
            $sub = block($layout[$i][$j], $level - 1, $rooms, $memo);
            foreach ($sub['dist'] as $a => $row) {
                foreach ($row as $b => $w) {
                    $adj[$id($i, $j, $a)][] = [$id($i, $j, $b), $w];
                }
            }
            foreach ($j === 0 ? $sub['from'] : [] as $key => $w) {
                $starts[$id($i, $j, $key)] = $w;
            }
            foreach ($j === $n - 1 ? $sub['to'] : [] as $key => $w) {
                $ends[$id($i, $j, $key)] = $w;
            }
            foreach (nodeSet($sub) as $key => $_) {
                [$p, $side] = [intdiv($key, 4), $key % 4];
                $node = $id($i, $j, $key);
                $exit = match ($side) {
                    NORTH => $i === 0 ? $j * $span + $p : null,
                    SOUTH => $i === $n - 1 ? $j * $span + $p : null,
                    WEST => $j === 0 ? $i * $span + $p : null,
                    EAST => $j === $n - 1 ? $i * $span + $p : null,
                };
                if ($exit !== null) {
                    $outer[$node] = $exit * 4 + $side;
                } elseif ($side === EAST || $side === SOUTH) {
                    $neighbour = $side === EAST ? $id($i, $j + 1, $p * 4 + WEST) : $id($i + 1, $j, $p * 4 + NORTH);
                    $adj[$node][] = [$neighbour, 1];
                    $adj[$neighbour][] = [$node, 1];
                }
            }
        }
    }

    $result = ['dist' => [], 'from' => [], 'to' => []];
    foreach ($outer as $node => $key) {
        foreach (dijkstra($adj, [$node => 0]) as $other => $d) {
            if (isset($outer[$other]) && $other !== $node) {
                $result['dist'][$key][$outer[$other]] = $d;
            }
        }
    }
    $fromStart = dijkstra($adj, $starts);
    $toEnd = dijkstra($adj, $ends);
    foreach ($outer as $node => $key) {
        if (isset($fromStart[$node]) && $key % 4 !== WEST) {
            $result['from'][$key] = $fromStart[$node];
        }
        if (isset($toEnd[$node]) && $key % 4 !== EAST) {
            $result['to'][$key] = $toEnd[$node];
        }
    }
    $result['best'] = min(array_map(fn(int $node, int $w) => ($fromStart[$node] ?? PHP_INT_MAX) + $w, array_keys($ends), $ends) ?: [-1]);
    return $memo[$level][$type] = $result;
}

function part1(array $rooms, string $start, int $levels): int
{
    $memo = [];
    return block($start, $levels, $rooms, $memo)['best'];
}

function part2(): int
{
    // Part 2 is the free final star: nothing to compute.
    return 0;
}

$rooms = parseRooms(file_get_contents($argv[1] ?? '../input.txt'));
echo 'Part 1: ' . part1($rooms, 'T', (int) ($argv[2] ?? 9)) . "\n";
echo 'Part 2: ' . part2() . "\n";
