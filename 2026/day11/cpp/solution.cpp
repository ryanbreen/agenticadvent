// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <algorithm>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <limits>
#include <sstream>
#include <string>
#include <vector>

using i64 = std::int64_t;

enum class Cond { None, Less, Greater };

struct Instruction {
    bool subtract;  // true: acc = x - acc, false: acc = acc + x
    i64 x;
    Cond cond;
    i64 limit;

    bool applies(i64 acc) const {
        switch (cond) {
            case Cond::Less: return acc < limit;
            case Cond::Greater: return acc > limit;
            default: return true;
        }
    }
    i64 forward(i64 acc) const { return subtract ? x - acc : acc + x; }
    // Both operations are involutions up to a shift, so the inverse is easy.
    i64 inverse(i64 acc) const { return subtract ? x - acc : acc - x; }
};

// Closed interval [lo, hi] of integers.
struct Interval {
    i64 lo, hi;
};

std::vector<Instruction> parseProgram(const std::string& filename) {
    std::vector<Instruction> program;
    std::ifstream file(filename);
    std::string line;
    while (std::getline(file, line)) {
        std::istringstream in(line);
        std::vector<std::string> t;
        for (std::string w; in >> w;) t.push_back(w);
        if (t.size() < 5) continue;
        Instruction ins{};
        // "acc = acc + X" or "acc = X - acc"
        ins.subtract = t[2] != "acc";
        ins.x = std::stoll(ins.subtract ? t[2] : t[4]);
        ins.cond = Cond::None;
        if (t.size() >= 9) {
            ins.cond = t[7] == "<" ? Cond::Less : Cond::Greater;
            ins.limit = std::stoll(t[8]);
        }
        program.push_back(ins);
    }
    return program;
}

i64 part1(const std::vector<Instruction>& program) {
    i64 acc = 2026;
    for (const auto& ins : program)
        if (ins.applies(acc)) acc = ins.forward(acc);
    return acc;
}

// Sort and merge touching intervals so the set stays small.
void coalesce(std::vector<Interval>& v) {
    std::sort(v.begin(), v.end(), [](const Interval& a, const Interval& b) { return a.lo < b.lo; });
    std::size_t n = 0;
    for (const auto& iv : v) {
        if (n > 0 && iv.lo <= v[n - 1].hi + 1)
            v[n - 1].hi = std::max(v[n - 1].hi, iv.hi);
        else
            v[n++] = iv;
    }
    v.resize(n);
}

// Run the program backwards over a set of disjoint intervals. Every step is a
// bijection on each side of its condition, so the preimage stays disjoint.
i64 part2(const std::vector<Instruction>& program) {
    constexpr i64 kMin = std::numeric_limits<i64>::min();
    constexpr i64 kMax = std::numeric_limits<i64>::max();

    std::vector<Interval> set{{2026, 2026}};
    std::vector<Interval> next;

    for (auto it = program.rbegin(); it != program.rend(); ++it) {
        const Instruction& ins = *it;
        next.clear();

        // Region where the instruction runs.
        i64 condLo = kMin, condHi = kMax;
        if (ins.cond == Cond::Less) condHi = ins.limit - 1;
        if (ins.cond == Cond::Greater) condLo = ins.limit + 1;

        for (const auto& [lo, hi] : set) {
            // Values that reach this interval by executing the instruction.
            i64 a = ins.inverse(lo), b = ins.inverse(hi);
            if (a > b) std::swap(a, b);
            a = std::max(a, condLo);
            b = std::min(b, condHi);
            if (a <= b) next.push_back({a, b});

            // Values that reach it by skipping the instruction.
            if (ins.cond == Cond::None) continue;
            if (lo < condLo) next.push_back({lo, std::min(hi, condLo - 1)});
            if (hi > condHi) next.push_back({std::max(lo, condHi + 1), hi});
        }
        set.swap(next);
        coalesce(set);
    }

    i64 total = 0;
    for (const auto& [lo, hi] : set) total += hi - lo + 1;
    return total;
}

int main() {
    const auto program = parseProgram("../input.txt");
    if (program.empty()) {
        std::cerr << "No instructions parsed from input file\n";
        return 1;
    }
    std::cout << "Part 1: " << part1(program) << '\n';
    std::cout << "Part 2: " << part2(program) << '\n';
}
