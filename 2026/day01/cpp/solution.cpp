// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <algorithm>
#include <cstdint>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <unordered_map>
#include <utility>
#include <vector>

namespace fs = std::filesystem;

using Count = std::pair<int, std::int64_t>;  // (occurrences, id)

std::vector<Count> countIds(const fs::path& path) {
    std::ifstream file(path);
    if (!file) {
        std::cerr << "Error opening file: " << path << '\n';
        return {};
    }

    std::unordered_map<std::int64_t, int> freq;
    std::int64_t id;
    while (file >> id) {
        ++freq[id];
    }

    std::vector<Count> counts;
    counts.reserve(freq.size());
    for (const auto& [value, n] : freq) {
        counts.emplace_back(n, value);
    }
    return counts;
}

// Product of the three IDs with the highest (or lowest) occurrence counts.
std::int64_t productOfThree(std::vector<Count>& counts, bool mostCommon) {
    auto byCount = [mostCommon](const Count& a, const Count& b) {
        return mostCommon ? a.first > b.first : a.first < b.first;
    };
    std::partial_sort(counts.begin(), counts.begin() + 3, counts.end(), byCount);
    return counts[0].second * counts[1].second * counts[2].second;
}

int main(int argc, char* argv[]) {
    fs::path inputPath = "../input.txt";
    if (argc > 0) {
        const fs::path candidate = fs::path(argv[0]).parent_path() / ".." / "input.txt";
        if (fs::exists(candidate)) {
            inputPath = candidate;
        }
    }

    auto counts = countIds(inputPath);
    if (counts.size() < 3) {
        std::cerr << "Need at least three distinct IDs\n";
        return 1;
    }

    std::cout << "Part 1: " << productOfThree(counts, true) << '\n';
    std::cout << "Part 2: " << productOfThree(counts, false) << '\n';
}
