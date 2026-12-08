#!/usr/bin/env ruby
# frozen_string_literal: true

ids = File.readlines(File.join(__dir__, '..', 'input.txt'), chomp: true).reject(&:empty?)
ranked = ids.tally.sort_by { |id, count| [count, id.to_i] }.map { |id, _| id.to_i }

puts "Part 1: #{ranked.last(3).reduce(:*)}"
puts "Part 2: #{ranked.first(3).reduce(:*)}"
