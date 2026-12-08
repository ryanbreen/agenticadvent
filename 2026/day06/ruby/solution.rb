#!/usr/bin/env ruby
# frozen_string_literal: true

TARGETS = { 1 => [47, 30], 2 => [29, 59], 3 => [56, 35] }.freeze
LIGHT = 2026

def parse(path)
  graph = Hash.new { |h, k| h[k] = [] }
  File.foreach(path, chomp: true) do |line|
    next if line.empty?

    id, rest = line.split('-')
    id = id.to_i
    rest.split(',').map(&:to_i).each do |other|
      graph[id] << other
      graph[other] << id
    end
  end
  graph.each_value(&:uniq!)
  graph
end

def distances_from(graph, start)
  dist = { start => 0 }
  queue = [start]
  queue.each do |node|
    graph[node].each do |nb|
      next if dist.key?(nb)

      dist[nb] = dist[node] + 1
      queue << nb
    end
  end
  dist
end

# Grid coordinates (relative to a corner) for every light, from the
# distances to two adjacent corners.
def grid_coordinates(graph, side)
  corners = graph.select { |_, nbs| nbs.size == 2 }.keys
  from_a = distances_from(graph, corners.first)
  corner_b = corners.find { |c| from_a[c] == side - 1 }
  from_b = distances_from(graph, corner_b)

  graph.keys.to_h do |id|
    y = (from_a[id] + from_b[id] - (side - 1)) / 2
    [id, [from_a[id] - y, y]]
  end
end

def orientations(max)
  [
    ->(x, y) { [x, y] }, ->(x, y) { [max - x, y] },
    ->(x, y) { [x, max - y] }, ->(x, y) { [max - x, max - y] },
    ->(x, y) { [y, x] }, ->(x, y) { [max - y, x] },
    ->(x, y) { [y, max - x] }, ->(x, y) { [max - y, max - x] }
  ]
end

def part1(coords, side)
  mid = (side - 1) / 2
  coords.key([mid, mid])
end

def part2(coords, side)
  (anchor, (ax, ay)), *rest = TARGETS.to_a
  orientations(side - 1).each do |orient|
    x, y = orient.call(*coords[anchor])
    dx = ax - x
    dy = ay - y
    placed = ->(id) { orient.call(*coords[id]).then { |px, py| [px + dx, py + dy] } }
    next unless rest.all? { |id, target| placed.call(id) == target }

    return placed.call(LIGHT).join(',')
  end
end

graph = parse(File.join(__dir__, '..', 'input.txt'))
side = Math.sqrt(graph.size).round
coords = grid_coordinates(graph, side)

puts "Part 1: #{part1(coords, side)}"
puts "Part 2: #{part2(coords, side)}"
