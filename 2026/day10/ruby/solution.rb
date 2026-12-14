#!/usr/bin/env ruby

DIRS = [[0, 1], [0, -1], [1, 0], [-1, 0]].freeze

# A region is a grid of walls, paths, robots (@) and shelters (S).
class Region
  def initialize(text)
    @rows = text.lines.map(&:chomp)
    @width = @rows.first.size
    @robots = cells('@')
    @shelters = cells('S')
  end

  # Cheapest total of individually routed robots, each to its own shelter.
  def individual_cost
    dists = @robots.map { |r| distances_from(r) }
    best = { 0 => 0 }
    dists.each do |dist|
      best = best.each_with_object(Hash.new(Float::INFINITY)) do |(mask, total), nxt|
        @shelters.each_with_index do |shelter, j|
          next if mask[j] == 1

          key = mask | (1 << j)
          nxt[key] = [nxt[key], total + dist.fetch(shelter, Float::INFINITY)].min
        end
      end
    end
    best.values.first
  end

  # Fewest broadcast instructions that leave every robot on a shelter at once,
  # found by A* over robot positions with "farthest robot from a shelter" as the estimate.
  def broadcast_cost
    moves = DIRS.map { |dr, dc| (0...@rows.size * @width).map { |i| step(i, dr, dc) || i } }
    goal = @shelters.sort
    to_shelter = @shelters.map { |s| distances_from(s) }
    nearest = Hash.new(Float::INFINITY)
    to_shelter.each { |d| d.each { |cell, n| nearest[cell] = n if n < nearest[cell] } }
    estimate = ->(state) { state.map { |p| nearest[p] }.max }

    start = @robots.sort
    cost = { start => 0 }
    queue = Hash.new { |h, f| h[f] = [] }
    queue[estimate.(start)] << [start, 0]
    (0..).each do |f|
      bucket = queue[f]
      while (state, g = bucket.pop)
        next if cost[state] < g
        return g if state == goal

        moves.each do |table|
          nxt = advance(state, table)
          next if cost.fetch(nxt, Float::INFINITY) <= g + 1

          cost[nxt] = g + 1
          queue[g + 1 + estimate.(nxt)] << [nxt, g + 1]
        end
      end
      queue.delete(f)
    end
  end

  private

  def cells(char)
    @rows.each_with_index.flat_map do |row, r|
      row.each_char.with_index.filter_map { |ch, c| r * @width + c if ch == char }
    end
  end

  def open?(r, c)
    r.between?(0, @rows.size - 1) && @rows[r][c] && @rows[r][c] != '#'
  end

  def step(index, dr, dc)
    r, c = index.divmod(@width)
    open?(r + dr, c + dc) ? (r + dr) * @width + c + dc : nil
  end

  def distances_from(source)
    dist = { source => 0 }
    queue = [source]
    queue.each do |cell|
      DIRS.each do |dr, dc|
        n = step(cell, dr, dc)
        next if n.nil? || dist.key?(n)

        dist[n] = dist[cell] + 1
        queue << n
      end
    end
    dist
  end

  # Every robot tries the move; one blocked by a wall or a stationary robot stays put.
  def advance(state, table)
    targets = state.map { |p| table[p] }
    movers = targets.zip(state).reject { |t, p| t == p }.map(&:first)
    return targets.sort if (movers & state).empty?

    loop do
      stay = state.each_index.select { |i| targets[i] == state[i] }.map { |i| state[i] }
      blocked = state.each_index.select { |i| targets[i] != state[i] && stay.include?(targets[i]) }
      break if blocked.empty?

      blocked.each { |i| targets[i] = state[i] }
    end
    targets.sort
  end
end

regions = File.read(File.join(__dir__, '..', 'input.txt')).split(/\n\n+/).map { |t| Region.new(t) }

puts "Part 1: #{regions.map(&:individual_cost).reduce(:*)}"
puts "Part 2: #{regions.map(&:broadcast_cost).reduce(:*)}"
