#!/usr/bin/env php
<?php
// Run: php solution.php

declare(strict_types=1);

// Every instruction is a linear equation over the unknown coordinates. An
// expression maps a location name (or '#x' / '#y' for the constant parts of
// the two coordinates) to its coefficient, and means "the sum of the terms".

/** Add $scale * $other into $expr, dropping terms that cancel out. */
function addScaled(array $expr, array $other, float $scale): array
{
    foreach ($other as $key => $coef) {
        $sum = ($expr[$key] ?? 0.0) + $scale * $coef;
        if (abs($sum) < 1e-9) {
            unset($expr[$key]);
        } else {
            $expr[$key] = $sum;
        }
    }
    return $expr;
}

/** Replace every already-solved location in $expr by its definition. */
function reduce(array $expr, array $solved): array
{
    foreach ($expr as $key => $coef) {
        if (isset($solved[$key])) {
            unset($expr[$key]);
            $expr = addScaled($expr, $solved[$key], $coef);
        }
    }
    return $expr;
}

/** Turn "expr == 0" into a definition of one location in terms of the others. */
function addEquation(array $expr, array &$solved): void
{
    $expr = reduce($expr, $solved);
    $pivot = null;
    foreach ($expr as $key => $_) {
        if ($key[0] !== '#') {
            $pivot = $key;
            break;
        }
    }
    if ($pivot === null) {
        return;
    }
    $coef = $expr[$pivot];
    unset($expr[$pivot]);
    $definition = addScaled([], $expr, -1 / $coef);

    foreach ($solved as $name => $other) {
        if (isset($other[$pivot])) {
            $scale = $other[$pivot];
            unset($other[$pivot]);
            $solved[$name] = addScaled($other, $definition, $scale);
        }
    }
    $solved[$pivot] = $definition;
}

function position(string $name, array $solved): string
{
    $expr = reduce([$name => 1.0], $solved);
    return round($expr['#x'] ?? 0.0) . ',' . round($expr['#y'] ?? 0.0);
}

$solved = [];
foreach (explode("\n", trim(file_get_contents(__DIR__ . '/../input.txt'))) as $line) {
    if (preg_match('/^(\w+) is at (-?\d+),(-?\d+)$/', $line, $m)) {
        // v = (x, y)
        $equation = [$m[1] => 1.0, '#x' => -(float)$m[2], '#y' => -(float)$m[3]];
    } elseif (preg_match('/^(\w+) is ([+-]\d+),([+-]\d+) from (\w+)$/', $line, $m)) {
        // y - x = (dx, dy)
        $equation = [$m[1] => 1.0, '#x' => -(float)$m[2], '#y' => -(float)$m[3]];
        $equation = addScaled($equation, [$m[4] => 1.0], -1.0);
    } elseif (preg_match('/^(\w+) is between (\w+) and (\w+)$/', $line, $m)) {
        // 2z - a - b = 0
        $equation = addScaled([$m[1] => 2.0], [$m[2] => 1.0], -1.0);
        $equation = addScaled($equation, [$m[3] => 1.0], -1.0);
    } else {
        continue;
    }
    addEquation($equation, $solved);
}

echo 'Part 1: ' . position('SHOVEL', $solved) . "\n";
echo 'Part 2: ' . position('X', $solved) . "\n";
