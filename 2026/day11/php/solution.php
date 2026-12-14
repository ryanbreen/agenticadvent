#!/usr/bin/env php
<?php
// Run: php solution.php

declare(strict_types=1);

const TARGET = 2026;
const RANGE = 10 ** 17;

/** @return list<array{string, int, ?string, int}> [op, operand, cmp, limit] */
function parse(string $text): array
{
    $pattern = '/^acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?$/';
    $program = [];
    foreach (preg_split('/\R/', trim($text)) as $line) {
        preg_match($pattern, trim($line), $m);
        $isAdd = $m[1] !== '';
        $program[] = [$isAdd, (int)($isAdd ? $m[1] : $m[2]), $m[3] ?? null, (int)($m[4] ?? 0)];
    }
    return $program;
}

function part1(array $program): int
{
    $acc = TARGET;
    foreach ($program as [$isAdd, $x, $cmp, $limit]) {
        if ($cmp === '<' && $acc >= $limit || $cmp === '>' && $acc <= $limit) {
            continue;
        }
        $acc = $isAdd ? $acc + $x : $x - $acc;
    }
    return $acc;
}

/**
 * Push a density over accumulator values through the program. Start with
 * every value in a wide range once; each piece is [lo, hi, count], meaning
 * count starting values currently sit on every integer in lo..hi. A condition
 * splits the pieces at its threshold, an instruction shifts or mirrors the
 * pieces it applies to, and overlapping pieces are merged by a sweep.
 */
function part2(array $program): int
{
    $pieces = [[-RANGE, RANGE, 1]];

    foreach ($program as [$isAdd, $x, $cmp, $limit]) {
        $moved = [];
        foreach ($pieces as [$lo, $hi, $n]) {
            // The part of lo..hi where the instruction runs, and the rest.
            [$inLo, $inHi, $outLo, $outHi] = match ($cmp) {
                '<' => [$lo, min($hi, $limit - 1), max($lo, $limit), $hi],
                '>' => [max($lo, $limit + 1), $hi, $lo, min($hi, $limit)],
                default => [$lo, $hi, 1, 0],
            };
            if ($inLo <= $inHi) {
                $moved[] = $isAdd ? [$inLo + $x, $inHi + $x, $n] : [$x - $inHi, $x - $inLo, $n];
            }
            if ($cmp !== null && $outLo <= $outHi) {
                $moved[] = [$outLo, $outHi, $n];
            }
        }
        $pieces = sweep($moved);
    }

    $total = 0;
    foreach ($pieces as [$lo, $hi, $n]) {
        if ($lo <= TARGET && TARGET <= $hi) {
            $total += $n;
        }
    }
    return $total;
}

/** Merge overlapping pieces into disjoint ones with summed counts. */
function sweep(array $pieces): array
{
    $delta = [];
    foreach ($pieces as [$lo, $hi, $n]) {
        $delta[$lo] = ($delta[$lo] ?? 0) + $n;
        $delta[$hi + 1] = ($delta[$hi + 1] ?? 0) - $n;
    }
    ksort($delta);

    $merged = [];
    $running = 0;
    $start = 0;
    foreach ($delta as $at => $change) {
        if ($running !== 0) {
            $merged[] = [$start, $at - 1, $running];
        }
        $running += $change;
        $start = $at;
    }
    return $merged;
}

$program = parse(file_get_contents(__DIR__ . '/../input.txt'));
echo 'Part 1: ', part1($program), "\n";
echo 'Part 2: ', part2($program), "\n";
