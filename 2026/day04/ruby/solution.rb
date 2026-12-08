#!/usr/bin/env ruby
# frozen_string_literal: true

# Shortest instruction count for a barcode: the smallest period p such that
# every known color in each residue class mod p agrees.
def shortest_period(barcode)
  chars = barcode.chars
  (1..chars.size).find do |period|
    slots = Array.new(period)
    chars.each_with_index.all? do |color, i|
      next true if color == '?'

      slot = i % period
      slots[slot] ||= color
      slots[slot] == color
    end
  end || 1
end

barcodes = File.readlines(File.join(__dir__, '..', 'input.txt'), chomp: true).reject(&:empty?)

puts "Part 1: #{barcodes.sum { |code| shortest_period(code) }}"
puts "Part 2: #{shortest_period(barcodes.join)}"
