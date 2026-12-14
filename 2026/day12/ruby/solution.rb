#!/usr/bin/env ruby
# frozen_string_literal: true

# Day 12: Unfathomable Workshop
#
# Every room has one door per wall, so a block of rooms touches the outside
# world only through its door cells ("ports"). Each block is summarised by the
# shortest distances between its boundary ports, and a block of level k is
# built from the summaries of the 19x19 blocks of level k-1 it contains.
# Ports that cannot reach any other boundary port are dead ends and are dropped.

SIZE = 19
DOOR = SIZE / 2
EXPANSIONS = 8
TOP = 0
BOTTOM = 1
LEFT = 2
RIGHT = 3
SIDE_KEY = 1 << 40

# adj[i] lists [j, distance] pairs; ports[i] is [side, offset] along that side.
Block = Struct.new(:ports, :adj)

# Binary min-heap of [distance, node] pairs.
class MinHeap
  def initialize = @items = []

  def empty? = @items.empty?

  def push(item)
    i = @items.size
    @items << item
    while i.positive?
      parent = (i - 1) / 2
      break if @items[parent][0] <= item[0]

      @items[i] = @items[parent]
      i = parent
    end
    @items[i] = item
  end

  def pop
    top = @items.first
    last = @items.pop
    unless @items.empty?
      i = 0
      loop do
        child = 2 * i + 1
        break if child >= @items.size

        child += 1 if child + 1 < @items.size && @items[child + 1][0] < @items[child][0]
        break if last[0] <= @items[child][0]

        @items[i] = @items[child]
        i = child
      end
      @items[i] = last
    end
    top
  end
end

def parse_input(text)
  text.scan(/^Room "(.)":\n\n(.*?)\n\n(.*?)(?:\n\n|\z)/m).to_h do |name, names, walls|
    [name, [names.split("\n").map(&:chars), walls.split("\n")]]
  end
end

def bfs(walls, row, col)
  dist = Array.new(SIZE) { Array.new(SIZE) }
  dist[row][col] = 0
  queue = [[row, col]]
  queue.each do |y, x|
    [[1, 0], [-1, 0], [0, 1], [0, -1]].each do |dy, dx|
      ny = y + dy
      nx = x + dx
      next unless ny.between?(0, SIZE - 1) && nx.between?(0, SIZE - 1)
      next unless walls[ny][nx] == '.' && dist[ny][nx].nil?

      dist[ny][nx] = dist[y][x] + 1
      queue << [ny, nx]
    end
  end
  dist
end

# Dijkstra over adj from the given sources; returns distances (nil = unreachable).
def dijkstra(adj, sources)
  dist = Array.new(adj.size)
  heap = MinHeap.new
  sources.each do |s|
    dist[s] = 0
    heap.push([0, s])
  end
  until heap.empty?
    d, u = heap.pop
    next if d > dist[u]

    adj[u].each do |v, w|
      nd = d + w
      next if dist[v] && dist[v] <= nd

      dist[v] = nd
      heap.push([nd, v])
    end
  end
  dist
end

# Keeps only the boundary ports that reach another boundary port.
def summarize(ports, adj, boundary)
  rows = boundary.map do |src|
    dist = dijkstra(adj, [src])
    boundary.filter_map { |dst| [dst, dist[dst]] if dst != src && dist[dst] }
  end
  keep = boundary.each_index.select { |i| rows[i].any? }
  index = keep.each_with_index.to_h { |b, n| [boundary[b], n] }
  Block.new(keep.map { |b| ports[boundary[b]] },
            keep.map { |b| rows[b].map { |dst, d| [index[dst], d] } })
end

def room_block(walls)
  doors = [[0, DOOR], [SIZE - 1, DOOR], [DOOR, 0], [DOOR, SIZE - 1]]
  dists = doors.map { |r, c| bfs(walls, r, c) }
  ports = doors.each_index.map { |side| [side, 0] }
  adj = doors.each_index.map do |i|
    doors.each_index.filter_map { |j| [j, dists[i][doors[j][0]][doors[j][1]]] if i != j && dists[i][doors[j][0]][doors[j][1]] }
  end
  summarize(ports, adj, (0..3).to_a)
end

# Builds the graph of a grid of blocks; returns the shared adjacency list and
# the ports (with global [side, offset]) lying on the outer boundary.
def assemble(grid, span)
  height = grid.size
  width = grid.first.size
  base = Array.new(height) { Array.new(width) }
  total = 0
  grid.each_with_index do |row, r|
    row.each_with_index do |block, c|
      base[r][c] = total
      total += block.ports.size
    end
  end
  lookup = grid.map { |row| row.map { |b| b.ports.each_with_index.to_h { |(side, off), i| [side * SIDE_KEY + off, i] } } }
  adj = Array.new(total) { [] }
  ports = Array.new(total)
  boundary = []
  grid.each_with_index do |row, r|
    row.each_with_index do |block, c|
      b = base[r][c]
      block.adj.each_with_index { |edges, i| adj[b + i].concat(edges.map { |j, d| [b + j, d] }) }
      block.ports.each_with_index do |(side, off), i|
        node = b + i
        ports[node] = side < LEFT ? [side, c * span + off] : [side, r * span + off]
        nr, nc, opposite = case side
                           when TOP then [r - 1, c, BOTTOM]
                           when BOTTOM then [r + 1, c, TOP]
                           when LEFT then [r, c - 1, RIGHT]
                           else [r, c + 1, LEFT]
                           end
        if nr.between?(0, height - 1) && nc.between?(0, width - 1)
          j = lookup[nr][nc][opposite * SIDE_KEY + off]
          adj[node] << [base[nr][nc] + j, 1] if j
        else
          boundary << node
        end
      end
    end
  end
  [adj, ports, boundary]
end

def part1(rooms)
  blocks = rooms.transform_values { |(_, walls)| room_block(walls) }
  span = 1
  EXPANSIONS.times do
    blocks = rooms.to_h do |name, (names, _)|
      adj, ports, boundary = assemble(names.map { |row| row.map { |t| blocks[t] } }, span)
      [name, summarize(ports, adj, boundary)]
    end
    span *= SIZE
  end
  names = rooms['T'].first
  adj, ports, boundary = assemble(names.map { |row| row.map { |t| blocks[t] } }, span)
  dist = dijkstra(adj, boundary.select { |i| ports[i][0] == LEFT })
  boundary.filter_map { |i| dist[i] if ports[i][0] == RIGHT }.min
end

def part2 = 0

if __FILE__ == $PROGRAM_NAME
  rooms = parse_input(File.read(File.join(__dir__, '..', 'input.txt')))
  puts "Part 1: #{part1(rooms)}"
  puts "Part 2: #{part2}"
end
