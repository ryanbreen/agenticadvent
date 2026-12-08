// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <string>

struct Input {
    std::string seed;
    std::uint64_t start = 0;
    std::uint64_t length = 0;
};

Input parseInput(const std::string& filename) {
    std::ifstream file(filename);
    if (!file) {
        std::cerr << "Error opening file: " << filename << '\n';
        std::exit(1);
    }
    Input in;
    std::string label;
    file >> label >> in.seed;
    file >> label >> label >> in.start;
    file >> label >> label >> in.length;
    return in;
}

// Step k (1-based) appends k letters, so after k steps the string holds
// seedLen + k(k+1)/2 letters. Step k copies, reversed, the k letters starting
// at index k-1, so an appended letter always comes from an earlier index.
// Walk a 0-based index back until it lands inside the seed.
char letterAt(const std::string& seed, std::uint64_t pos) {
    const std::uint64_t seedLen = seed.size();
    while (pos >= seedLen) {
        const std::uint64_t extra = pos - seedLen;  // 0-based offset past the seed
        // Smallest k with k(k+1)/2 > extra.
        auto k = static_cast<std::uint64_t>((std::sqrt(8.0 * static_cast<double>(extra) + 1.0) - 1.0) / 2.0);
        while (k * (k + 1) / 2 <= extra) ++k;
        while (k > 1 && k * (k - 1) / 2 > extra) --k;
        const std::uint64_t offset = extra - k * (k - 1) / 2;  // 0..k-1 within step k
        pos = 2 * k - 2 - offset;
    }
    return seed[pos];
}

std::string password(const Input& in, std::uint64_t start) {
    std::string result;
    result.reserve(in.length);
    for (std::uint64_t i = 0; i < in.length; ++i) {
        result += letterAt(in.seed, start - 1 + i);  // start is 1-based
    }
    return result;
}

int main() {
    const Input in = parseInput("../input.txt");
    std::cout << "Part 1: " << password(in, in.start) << '\n';
    std::cout << "Part 2: " << password(in, in.start + 100000000000000ULL) << '\n';
}
