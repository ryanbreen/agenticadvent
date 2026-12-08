#!/usr/bin/env php
<?php
// Run: php solution.php

declare(strict_types=1);

$ids = file(__DIR__ . '/../input.txt', FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES);
$counts = array_count_values($ids);

// Sort by frequency descending; ties broken by ID so the order is deterministic.
uksort($counts, fn($a, $b) => $counts[$b] <=> $counts[$a] ?: $a <=> $b);

$product = fn(array $keys): int => array_product(array_map('intval', $keys));

$ranked = array_keys($counts);
echo 'Part 1: ', $product(array_slice($ranked, 0, 3)), "\n";
echo 'Part 2: ', $product(array_slice($ranked, -3)), "\n";
