#!/usr/bin/env php
<?php
// Run: php solution.php

const MAX_DIGITS = 4;
const MAX_PRESSES = 3;

/** Parse the button labels into closures mapping a value to the next value. */
function parseButtons(string $text): array
{
    preg_match_all('/\[([^\]]+)\]/', $text, $matches);
    $buttons = [];
    foreach ($matches[1] as $label) {
        $buttons[] = match (true) {
            $label === 'oct' => fn(int $n): int => (int) decoct($n),
            $label === 'bksp' => fn(int $n): int => intdiv($n, 10),
            $label[0] === '*' => fn(int $n): int => $n * (int) substr($label, 1),
            $label[0] === '/' => fn(int $n): int => intdiv($n, (int) substr($label, 1)),
            str_contains($label, '->') => (function () use ($label) {
                [$from, $to] = explode('->', $label);
                return fn(int $n): int => (int) str_replace($from, $to, (string) $n);
            })(),
            default => fn(int $n): int => (int) ($n . $label),
        };
    }
    return $buttons;
}

/** Sum of every value reachable in at most $maxPresses presses (no display limit). */
function part1(array $buttons): int
{
    $seen = [0 => true];
    $frontier = [0];
    for ($press = 0; $press < MAX_PRESSES; $press++) {
        $next = [];
        foreach ($frontier as $value) {
            foreach ($buttons as $button) {
                $result = $button($value);
                if (!isset($seen[$result])) {
                    $seen[$result] = true;
                    $next[] = $result;
                }
            }
        }
        $frontier = $next;
    }
    return array_sum(array_keys($seen));
}

/** Sum of every value reachable with any number of presses on a four-digit display. */
function part2(array $buttons): int
{
    $limit = 10 ** MAX_DIGITS;
    $seen = [0 => true];
    $stack = [0];
    while ($stack) {
        $value = array_pop($stack);
        foreach ($buttons as $button) {
            $result = $button($value);
            if ($result < $limit && !isset($seen[$result])) {
                $seen[$result] = true;
                $stack[] = $result;
            }
        }
    }
    return array_sum(array_keys($seen));
}

$buttons = parseButtons(file_get_contents(__DIR__ . '/../input.txt'));
echo 'Part 1: ' . part1($buttons) . "\n";
echo 'Part 2: ' . part2($buttons) . "\n";
