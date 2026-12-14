#!/usr/bin/env ruby
# frozen_string_literal: true

# Directions: up, down, left, right. Each tile shape connects in exactly two.
U, D, L, R = 1, 2, 4, 8
OPPOSITE = { U => D, D => U, L => R, R => L }.freeze
DELTAS = { U => [-1, 0], D => [1, 0], L => [0, -1], R => [0, 1] }.freeze

SHAPES = { '|' => U | D, '-' => L | R, 'F' => D | R, '7' => D | L, 'L' => U | R, 'J' => U | L }.freeze
COST = { '|' => 2, '-' => 3, 'F' => 5, '7' => 7, 'L' => 11, 'J' => 13 }.freeze
NAMES = SHAPES.keys.freeze
CONNS = SHAPES.values.freeze
ALL = (1 << NAMES.size) - 1

# For each direction, the set of shapes (as a bitmask) that do / don't connect that way.
WITH = DELTAS.keys.to_h { |d| [d, CONNS.each_index.sum { |i| CONNS[i] & d != 0 ? 1 << i : 0 }] }.freeze
WITHOUT = WITH.transform_values { |m| ALL & ~m }.freeze

class Board
  attr_reader :height, :width

  def initialize(lines)
    @height = lines.size
    @width = lines.first.size
    @open = lines.join.chars.map { |c| c != '#' }
    @start = lines.join.chars.map do |c|
      c == '.' ? ALL : (NAMES.index(c) ? 1 << NAMES.index(c) : 0)
    end
    @total = @open.count(true)
    @neighbors = Array.new(@start.size) { |i| neighbors_of(i) }
  end

  def initial = @start.dup

  # Arc-consistency: narrow each tile's possible shapes until nothing changes.
  # Returns the tiles whose options changed, or nil on contradiction.
  def propagate(domains, queue = domains.each_index.select { |i| @open[i] })
    changed = queue.dup
    until queue.empty?
      i = queue.pop
      dom = domains[i]
      @neighbors[i].each do |dir, j|
        if j.nil?
          dom &= WITHOUT[dir]
          next
        end
        allowed = 0
        allowed |= WITH[OPPOSITE[dir]] if dom & WITH[dir] != 0
        allowed |= WITHOUT[OPPOSITE[dir]] if dom & WITHOUT[dir] != 0
        narrowed = domains[j] & allowed
        next if narrowed == domains[j]
        return nil if narrowed.zero?

        domains[j] = narrowed
        queue << j
        changed << j
      end
      return nil if dom.zero?

      if dom != domains[i]
        domains[i] = dom
        queue << i
        changed << i
      end
    end
    changed
  end

  def cost(domains)
    domains.each_with_index.sum do |dom, i|
      next 0 unless dom.nobits?(dom - 1) && dom != 0

      (1 + i / @width + 1000 * (i % @width)) * COST[NAMES[dom.bit_length - 1]]
    end
  end

  # Depth-first search for a full assignment forming a single loop.
  # Expects domains that have already been propagated.
  def solve_loop(domains)
    pick = domains.index { |dom| dom.anybits?(dom - 1) }
    return (single_loop?(domains) ? domains : nil) if pick.nil?

    domains[pick].digits(2).each_with_index do |bit, k|
      next if bit.zero?

      trial = domains.dup
      trial[pick] = 1 << k
      changed = propagate(trial, [pick])
      next if changed.nil? || premature_cycle?(trial, changed)

      result = solve_loop(trial)
      return result if result
    end
    nil
  end

  private

  def neighbors_of(i)
    r, c = i.divmod(@width)
    DELTAS.map do |dir, (dr, dc)|
      nr = r + dr
      nc = c + dc
      inside = nr.between?(0, @height - 1) && nc.between?(0, @width - 1)
      [dir, inside && @open[nr * @width + nc] ? nr * @width + nc : nil]
    end
  end

  # True if a tile that just became decided lies on a closed loop that
  # leaves other tiles outside it.
  def premature_cycle?(domains, changed)
    total = @total
    seen = {}
    changed.any? do |start|
      next false if seen[start] || !decided?(domains[start])

      prev = nil
      cur = start
      length = 0
      loop do
        conn = CONNS[domains[cur].bit_length - 1]
        step = @neighbors[cur].find { |dir, j| conn & dir != 0 && j != prev }
        nxt = step&.last
        break false if nxt.nil? || !decided?(domains[nxt])

        prev = cur
        cur = nxt
        seen[cur] = true
        length += 1
        break length != total if cur == start
        break false if length > total
      end
    end
  end

  def decided?(dom) = dom.nobits?(dom - 1)

  def single_loop?(domains)
    total = @total
    start = @open.index(true)
    prev = nil
    cur = start
    count = 0
    loop do
      count += 1
      conn = CONNS[domains[cur].bit_length - 1]
      nxt = @neighbors[cur].find { |dir, j| conn & dir != 0 && j != prev }&.last
      nxt = @neighbors[cur].find { |dir, _| conn & dir != 0 }.last if nxt.nil?
      prev, cur = cur, nxt
      break if cur == start || count > total
    end
    count == total
  end
end

lines = File.readlines(File.join(__dir__, '..', 'input.txt'), chomp: true).reject(&:empty?)
board = Board.new(lines)

partial = board.initial
board.propagate(partial)
puts "Part 1: #{board.cost(partial)}"

solved = board.solve_loop(partial)
puts "Part 2: #{board.cost(solved)}"
