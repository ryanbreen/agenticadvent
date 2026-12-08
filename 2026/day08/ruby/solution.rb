#!/usr/bin/env ruby

# Every character of the extended string is a copy of an earlier one, so each
# position is traced back to the seed instead of building the string.

PART2_OFFSET = 100_000_000_000_000

input = File.read(File.join(__dir__, '..', 'input.txt'))
seed = input[/Seed:\s*(\w+)/, 1]
start = input[/Password start:\s*(\d+)/, 1].to_i
length = input[/Password length:\s*(\d+)/, 1].to_i

# Length of the string after `step` steps.
def length_after(seed_size, step) = seed_size + step * (step + 1) / 2

# Letter at 0-based index `index` of the fully extended string.
def letter_at(seed, index)
  size = seed.size
  while index >= size
    # Smallest step whose result is longer than index.
    step = Integer.sqrt(2 * (index - size)) 
    step += 1 while length_after(size, step) <= index
    step -= 1 while step > 1 && length_after(size, step - 1) > index
    offset = index - length_after(size, step - 1)
    # Step copies `step` letters starting at index step-1, reversed.
    index = (step - 1) + (step - 1 - offset)
  end
  seed[index]
end

def password(seed, start, length)
  Array.new(length) { |i| letter_at(seed, start - 1 + i) }.join
end

puts "Part 1: #{password(seed, start, length)}"
puts "Part 2: #{password(seed, start + PART2_OFFSET, length)}"
