// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <algorithm>
#include <fstream>
#include <iostream>
#include <string>
#include <utility>
#include <vector>

struct Forest {
    int height = 0;
    int width = 0;
    std::vector<std::string> rows;
    std::vector<std::pair<int, int>> trees;

    bool hasTree(int r, int c) const {
        return r >= 0 && r < height && c >= 0 && c < width && rows[r][c] == '#';
    }
};

Forest parseInput(const std::string& filename) {
    Forest forest;
    std::ifstream file(filename);
    std::string line;
    while (std::getline(file, line)) {
        if (line.empty()) continue;
        const int r = static_cast<int>(forest.rows.size());
        for (int c = 0; c < static_cast<int>(line.size()); ++c) {
            if (line[c] == '#') forest.trees.emplace_back(r, c);
        }
        forest.width = std::max(forest.width, static_cast<int>(line.size()));
        forest.rows.push_back(std::move(line));
    }
    forest.height = static_cast<int>(forest.rows.size());
    return forest;
}

// Treat every ordered pair of trees as one side of a square, rotated 90 degrees
// to find the other two corners. Each square is found once per side (4 times).
std::pair<long, long> countSquares(const Forest& forest) {
    long aligned = 0;
    long any = 0;
    for (const auto& [r1, c1] : forest.trees) {
        for (const auto& [r2, c2] : forest.trees) {
            if (r1 == r2 && c1 == c2) continue;
            const int dr = r2 - r1;
            const int dc = c2 - c1;
            if (forest.hasTree(r2 - dc, c2 + dr) && forest.hasTree(r1 - dc, c1 + dr)) {
                ++any;
                if (dr == 0 || dc == 0) ++aligned;
            }
        }
    }
    return {aligned / 4, any / 4};
}

int main() {
    const Forest forest = parseInput("../input.txt");
    if (forest.trees.empty()) {
        std::cerr << "No trees parsed from input file\n";
        return 1;
    }
    const auto [part1, part2] = countSquares(forest);
    std::cout << "Part 1: " << part1 << "\nPart 2: " << part2 << std::endl;
    return 0;
}
