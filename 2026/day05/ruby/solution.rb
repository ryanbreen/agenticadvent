#!/usr/bin/env ruby
# frozen_string_literal: true

require 'set'

MAX_DIGITS = 4

def parse_button(token)
  case token
  when /\A\d+\z/ then ->(v) { v.zero? ? token.to_i : "#{v}#{token}".to_i }
  when /\A\*(\d+)\z/ then ->(v) { v * Regexp.last_match(1).to_i }
  when %r{\A/(\d+)\z} then ->(v) { v / Regexp.last_match(1).to_i }
  when /\A(\d+)->(\d+)\z/
    from = Regexp.last_match(1)
    to = Regexp.last_match(2)
    ->(v) { v.to_s.gsub(from, to).to_i }
  when 'oct' then ->(v) { v.to_s(8).to_i }
  when 'bksp' then ->(v) { v / 10 }
  else raise ArgumentError, "unknown button: #{token}"
  end
end

buttons = File.read(File.join(__dir__, '..', 'input.txt')).scan(/\[([^\]]+)\]/).flatten.map { parse_button(_1) }

def reachable(buttons, max_presses: nil, limit: nil)
  seen = Set[0]
  frontier = [0]
  presses = 0
  until frontier.empty? || presses == max_presses
    frontier = frontier.flat_map { |v| buttons.map { |b| b.call(v) } }
                       .reject { |n| limit && n > limit }
                       .select { |n| seen.add?(n) }
    presses += 1
  end
  seen.sum
end

puts "Part 1: #{reachable(buttons, max_presses: 3)}"
puts "Part 2: #{reachable(buttons, limit: 10**MAX_DIGITS - 1)}"
