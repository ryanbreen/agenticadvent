#!/usr/bin/env php
<?php

declare(strict_types=1);

const UNKNOWN = -1;
const OFF = 0;
const ON = 1;

// Directions: 0 up, 1 right, 2 down, 3 left.
const STEPS = [[-1, 0], [0, 1], [1, 0], [0, -1]];

// Edge mask (bit per direction) => print cost.
const COST_BY_MASK = [
    0b0101 => 2,  // |
    0b1010 => 3,  // -
    0b0110 => 5,  // F
    0b1100 => 7,  // 7
    0b0011 => 11, // L
    0b1001 => 13, // J
];

const MASK_BY_SHAPE = [
    '|' => 0b0101,
    '-' => 0b1010,
    'F' => 0b0110,
    '7' => 0b1100,
    'L' => 0b0011,
    'J' => 0b1001,
];

final class Contradiction extends Exception
{
}

/**
 * Each open tile has four edges (up/right/down/left) that are on or off.
 * Every tile needs exactly two edges on, and the finished board must form a
 * single loop. Propagation fixes forced edges; search covers the rest.
 */
final class Board
{
    private int $width;
    private int $size;
    private int $tiles = 0;
    private int $edgesOn = 0;

    /** @var bool[] */
    private array $open = [];
    /** @var int[] neighbor index per tile*4+direction, or -1 */
    private array $neighbor = [];
    /** @var int[] edge state per tile*4+direction */
    private array $state = [];
    /** @var int[] opposite end of the path each tile belongs to */
    private array $farEnd;
    /** @var array[] undo log */
    private array $trail = [];
    /** @var int[] tiles awaiting propagation */
    private array $pending = [];

    /** @param string[] $rows */
    public function __construct(private array $rows)
    {
        $height = count($rows);
        $this->width = strlen($rows[0]);
        $this->size = $height * $this->width;
        $this->farEnd = range(0, $this->size - 1);

        foreach ($rows as $row) {
            foreach (str_split($row) as $ch) {
                $this->open[] = $ch !== '#';
            }
        }
        $this->tiles = count(array_filter($this->open));

        for ($i = 0; $i < $this->size; $i++) {
            [$r, $c] = [intdiv($i, $this->width), $i % $this->width];
            foreach (STEPS as $d => [$dr, $dc]) {
                $nr = $r + $dr;
                $nc = $c + $dc;
                $j = -1;
                if ($this->open[$i] && $nr >= 0 && $nr < $height && $nc >= 0 && $nc < $this->width
                    && $this->open[$nr * $this->width + $nc]) {
                    $j = $nr * $this->width + $nc;
                }
                $this->neighbor[$i * 4 + $d] = $j;
                $this->state[$i * 4 + $d] = $j >= 0 ? UNKNOWN : OFF;
            }
        }
    }

    private function setEdge(int $i, int $d, int $value): void
    {
        $current = $this->state[$i * 4 + $d];
        if ($current === $value) {
            return;
        }
        if ($current !== UNKNOWN) {
            throw new Contradiction();
        }
        $j = $this->neighbor[$i * 4 + $d];
        $back = ($d + 2) % 4;
        $this->state[$i * 4 + $d] = $value;
        $this->state[$j * 4 + $back] = $value;
        $this->trail[] = [$i * 4 + $d, $j * 4 + $back];
        if ($value === ON) {
            $this->join($i, $j);
        }
        $this->pending[] = $i;
        $this->pending[] = $j;
    }

    private function join(int $u, int $v): void
    {
        $a = $this->farEnd[$u];
        $b = $this->farEnd[$v];
        $this->edgesOn++;
        $closing = $a === $v;
        $this->trail[] = [$a, $b, $this->farEnd[$a], $this->farEnd[$b], $closing];
        if ($closing) {
            if ($this->edgesOn !== $this->tiles) {
                throw new Contradiction();
            }
            return;
        }
        $this->farEnd[$a] = $b;
        $this->farEnd[$b] = $a;
    }

    private function undoTo(int $mark): void
    {
        $this->pending = [];
        while (count($this->trail) > $mark) {
            $entry = array_pop($this->trail);
            if (count($entry) === 2) {
                $this->state[$entry[0]] = UNKNOWN;
                $this->state[$entry[1]] = UNKNOWN;
            } else {
                [$a, $b, $oldA, $oldB, $closing] = $entry;
                $this->edgesOn--;
                if (!$closing) {
                    $this->farEnd[$a] = $oldA;
                    $this->farEnd[$b] = $oldB;
                }
            }
        }
    }

    private function propagate(): void
    {
        while ($this->pending) {
            $i = array_pop($this->pending);
            $on = 0;
            $unknown = 0;
            for ($d = 0; $d < 4; $d++) {
                $edge = $this->state[$i * 4 + $d];
                $on += $edge === ON ? 1 : 0;
                $unknown += $edge === UNKNOWN ? 1 : 0;
            }
            if ($on > 2 || $on + $unknown < 2) {
                throw new Contradiction();
            }
            if ($unknown > 0 && ($on === 2 || $on + $unknown === 2)) {
                $value = $on === 2 ? OFF : ON;
                for ($d = 0; $d < 4; $d++) {
                    if ($this->state[$i * 4 + $d] === UNKNOWN) {
                        $this->setEdge($i, $d, $value);
                    }
                }
            }
        }
    }

    public function seed(): void
    {
        foreach ($this->open as $i => $isOpen) {
            if (!$isOpen) {
                continue;
            }
            $shape = $this->rows[intdiv($i, $this->width)][$i % $this->width];
            if (isset(MASK_BY_SHAPE[$shape])) {
                for ($d = 0; $d < 4; $d++) {
                    $this->setEdge($i, $d, (MASK_BY_SHAPE[$shape] >> $d) & 1 ? ON : OFF);
                }
            }
            $this->pending[] = $i;
        }
        $this->propagate();
    }

    public function total(): int
    {
        $total = 0;
        foreach ($this->open as $i => $isOpen) {
            if (!$isOpen) {
                continue;
            }
            $mask = 0;
            $count = 0;
            for ($d = 0; $d < 4; $d++) {
                if ($this->state[$i * 4 + $d] === ON) {
                    $mask |= 1 << $d;
                    $count++;
                }
            }
            if ($count === 2) {
                $row = intdiv($i, $this->width);
                $col = $i % $this->width;
                $total += COST_BY_MASK[$mask] * (1 + $row + 1000 * $col);
            }
        }
        return $total;
    }

    /** Picks an undecided edge on the most constrained tile. */
    private function nextChoice(): ?array
    {
        $best = null;
        $bestKey = PHP_INT_MAX;
        foreach ($this->open as $i => $isOpen) {
            if (!$isOpen) {
                continue;
            }
            $unknown = 0;
            $on = 0;
            for ($d = 0; $d < 4; $d++) {
                $edge = $this->state[$i * 4 + $d];
                $unknown += $edge === UNKNOWN ? 1 : 0;
                $on += $edge === ON ? 1 : 0;
            }
            if ($unknown === 0) {
                continue;
            }
            $key = $unknown * 8 - $on;
            if ($key < $bestKey) {
                $bestKey = $key;
                $best = $i;
            }
        }
        if ($best === null) {
            return null;
        }
        for ($d = 0; $d < 4; $d++) {
            if ($this->state[$best * 4 + $d] === UNKNOWN) {
                return [$best, $d];
            }
        }
        return null;
    }

    /** Depth-first search for the loop; returns its print time or null. */
    public function solve(): ?int
    {
        $choice = $this->nextChoice();
        if ($choice === null) {
            return $this->edgesOn === $this->tiles ? $this->total() : null;
        }
        [$i, $d] = $choice;
        foreach ([ON, OFF] as $value) {
            $mark = count($this->trail);
            try {
                $this->setEdge($i, $d, $value);
                $this->propagate();
                $result = $this->solve();
            } catch (Contradiction) {
                $result = null;
            }
            $this->undoTo($mark);
            if ($result !== null) {
                return $result;
            }
        }
        return null;
    }
}

$rows = preg_split('/\s+/', trim(file_get_contents(__DIR__ . '/../input.txt')));
$board = new Board($rows);
$board->seed();
echo 'Part 1: ', $board->total(), PHP_EOL;
echo 'Part 2: ', $board->solve(), PHP_EOL;
