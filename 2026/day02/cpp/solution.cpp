// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <array>
#include <fstream>
#include <iostream>
#include <string>
#include <string_view>

constexpr int kColors = 6;
constexpr std::string_view kOrder = "roygbv";

// Distance from waypoint `from` to the next waypoint `to` (a full lap if equal).
constexpr int distance(int from, int to) {
    const int d = (to - from + kColors) % kColors;
    return d == 0 ? kColors : d;
}

int main() {
    std::ifstream file("../input.txt");
    if (!file) {
        std::cerr << "Error opening ../input.txt\n";
        return 1;
    }
    std::string program;
    std::getline(file, program);

    std::array<long, kColors> counts{};
    long part1 = 0;
    int pos = 0;
    for (const char c : program) {
        const auto target = kOrder.find(c);
        if (target == std::string_view::npos) continue;
        part1 += distance(pos, static_cast<int>(target));
        pos = static_cast<int>(target);
        ++counts[target];
    }

    // Greedy: always take the furthest available color.
    long part2 = 0;
    pos = 0;
    for (;;) {
        int best = -1;
        for (int d = kColors; d >= 1 && best < 0; --d) {
            const int color = (pos + d) % kColors;
            if (counts[color] > 0) best = color;
        }
        if (best < 0) break;
        part2 += distance(pos, best);
        --counts[best];
        pos = best;
    }

    std::cout << "Part 1: " << part1 << "\nPart 2: " << part2 << '\n';
}
