#!/usr/bin/env ruby

COLORS = 'roygbv'
SIZE = COLORS.size

program = File.read(File.join(__dir__, '..', 'input.txt')).strip.chars.map { COLORS.index(_1) }

# Distance from waypoint `from` to the next waypoint of color `to` (1..SIZE).
def distance(from, to) = (to - from - 1) % SIZE + 1

def part1(program)
  program.each_with_object([0, 0]) do |color, state|
    position, total = state
    state[0] = color
    state[1] = total + distance(position, color)
  end.last
end

def part2(program)
  remaining = program.tally
  position = 0
  total = 0

  program.size.times do
    color = remaining.keys.max_by { distance(position, _1) }
    total += distance(position, color)
    position = color
    remaining[color] -= 1
    remaining.delete(color) if remaining[color].zero?
  end

  total
end

puts "Part 1: #{part1(program)}"
puts "Part 2: #{part2(program)}"
