#!/usr/bin/env ruby

# Every description is a linear equation over the locations on one axis, and a
# location can be described more than once. The system is solved by Gaussian
# elimination, always pivoting on the equation with the fewest unknowns, which
# stays cheap because the equations are sparse and mostly chain from known points.
Rule = Struct.new(:name, :kind, :args)

RULES = File.foreach(File.join(__dir__, '..', 'input.txt'), chomp: true).filter_map do |line|
  case line
  when /\A(\w+) is at (-?\d+),(-?\d+)\z/
    Rule.new($1, :at, [$2.to_i, $3.to_i])
  when /\A(\w+) is ([-+]\d+),([-+]\d+) from (\w+)\z/
    Rule.new($1, :offset, [$2.to_i, $3.to_i, $4])
  when /\A(\w+) is between (\w+) and (\w+)\z/
    Rule.new($1, :between, [$2, $3])
  end
end

# An equation is [coefficients, constant], meaning sum(coef * location) == constant.
def equation(rule, axis)
  terms = Hash.new(0r)
  terms[rule.name] += 1
  case rule.kind
  when :at
    [terms, Rational(rule.args[axis])]
  when :offset
    terms[rule.args[2]] -= 1
    [terms, Rational(rule.args[axis])]
  when :between
    rule.args.each { |other| terms[other] -= 1r / 2 }
    [terms, 0r]
  end
end

def substitute(equation, pivot_name, pivot)
  terms, const = equation
  factor = terms[pivot_name]
  return equation if factor.zero?

  pivot_terms, pivot_const = pivot
  merged = terms.dup
  pivot_terms.each { |other, coef| merged[other] -= factor * coef }
  merged.delete(pivot_name)
  [merged.reject { |_, v| v.zero? }.tap { |t| t.default = 0r }, const - factor * pivot_const]
end

def solve(axis)
  pending = RULES.map { |rule| equation(rule, axis) }
  pivots = []
  until pending.empty?
    pending.sort_by! { |terms, _| terms.size }
    terms, const = pending.shift
    next if terms.empty?

    name = terms.keys.first
    pivot = [terms.transform_values { |v| v / terms[name] }.tap { |t| t.default = 0r }, const / terms[name]]
    pivots << [name, pivot]
    pending.map! { |eq| substitute(eq, name, pivot) }
  end

  pivots.reverse.each_with_object({}) do |(name, (terms, const)), known|
    others = terms.reject { |other, _| other == name }
    known[name] = const - others.sum { |other, coef| coef * known.fetch(other, 0) } if others.keys.all? { |o| known.key?(o) }
  end
end

SOLUTION = [solve(0), solve(1)]

def locate(name)
  SOLUTION.map { |axis| axis.fetch(name).to_i }.join(',')
end

puts "Part 1: #{locate('SHOVEL')}"
puts "Part 2: #{locate('X')}"
