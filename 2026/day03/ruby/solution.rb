#!/usr/bin/env ruby

grid = File.readlines(File.join(__dir__, '..', 'input.txt'), chomp: true).reject(&:empty?)
height = grid.size
width = grid.first.size

trees = []
grid.each_with_index do |row, y|
  row.each_char.with_index { |ch, x| trees << [x, y] if ch == '#' }
end

tree = Array.new(height) { |y| Array.new(width) { |x| grid[y][x] == '#' } }
tree_at = ->(x, y) { x.between?(0, width - 1) && y.between?(0, height - 1) && tree[y][x] }

# Count squares by treating every ordered pair of trees as one directed edge and
# rotating it a quarter turn; each square is found once per edge, so divide by 4.
# With `axis_only`, only horizontal edges are considered (grid-aligned squares).
def count_squares(trees, tree_at, axis_only:)
  found = 0
  trees.each do |x1, y1|
    trees.each do |x2, y2|
      dx = x2 - x1
      dy = y2 - y1
      next if dx.zero? && dy.zero?
      next if axis_only && dy != 0

      found += 1 if tree_at.call(x1 - dy, y1 + dx) && tree_at.call(x2 - dy, y2 + dx)
    end
  end
  axis_only ? found / 2 : found / 4
end

puts "Part 1: #{count_squares(trees, tree_at, axis_only: true)}"
puts "Part 2: #{count_squares(trees, tree_at, axis_only: false)}"
