#!/usr/bin/env ruby
# frozen_string_literal: true

Instruction = Struct.new(:reflect, :operand, :cmp, :limit)

PATTERN = /\Aacc = (?:acc \+ (?<add>-?\d+)|(?<sub>-?\d+) - acc)(?: if acc (?<cmp>[<>]) (?<lim>-?\d+))?\z/

def parse(text)
  text.each_line(chomp: true).reject(&:empty?).map do |line|
    m = PATTERN.match(line) or raise "bad line: #{line}"
    Instruction.new(!m[:sub].nil?, (m[:add] || m[:sub]).to_i, m[:cmp], m[:lim]&.to_i)
  end
end

def applies?(ins, acc)
  case ins.cmp
  when '<' then acc < ins.limit
  when '>' then acc > ins.limit
  else true
  end
end

def run(program, acc)
  program.each do |ins|
    next unless applies?(ins, acc)

    acc = ins.reflect ? ins.operand - acc : acc + ins.operand
  end
  acc
end

# Sorted, disjoint, non-adjacent [lo, hi] integer intervals.
def normalize(intervals)
  intervals.sort.each_with_object([]) do |(lo, hi), merged|
    if merged.any? && lo <= merged.last[1] + 1
      merged.last[1] = [merged.last[1], hi].max
    else
      merged << [lo, hi]
    end
  end
end

def clip(intervals, lo, hi)
  intervals.filter_map do |a, b|
    a = [a, lo].max
    b = [b, hi].min
    [a, b] if a <= b
  end
end

# Inputs that the instruction maps into +intervals+, plus those it skips.
def preimage(ins, intervals)
  moved = intervals.map do |lo, hi|
    ins.reflect ? [ins.operand - hi, ins.operand - lo] : [lo - ins.operand, hi - ins.operand]
  end
  return normalize(moved) unless ins.cmp

  inf = Float::INFINITY
  ran, skipped =
    if ins.cmp == '<'
      [[-inf, ins.limit - 1], [ins.limit, inf]]
    else
      [[ins.limit + 1, inf], [-inf, ins.limit]]
    end
  normalize(clip(moved, *ran) + clip(intervals, *skipped))
end

def count_inputs(program, target)
  intervals = program.reverse.reduce([[target, target]]) { |set, ins| preimage(ins, set) }
  intervals.sum { |lo, hi| hi - lo + 1 }
end

program = parse(File.read(File.join(__dir__, '..', 'input.txt')))

puts "Part 1: #{run(program, 2026)}"
puts "Part 2: #{count_inputs(program, 2026)}"
