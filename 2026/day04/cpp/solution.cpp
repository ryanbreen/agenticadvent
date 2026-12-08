// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <fstream>
#include <iostream>
#include <string>
#include <string_view>
#include <vector>

// Smallest period p such that every known color in the barcode agrees with a
// string repeating with period p ('?' matches anything).
std::size_t shortestPeriod(std::string_view barcode) {
    const std::size_t n = barcode.size();
    if (n == 0) return 1;

    std::vector<char> slot;
    for (std::size_t p = 1; p < n; ++p) {
        slot.assign(p, '?');
        bool fits = true;
        for (std::size_t i = 0; i < n && fits; ++i) {
            const char c = barcode[i];
            if (c == '?') continue;
            char& s = slot[i % p];
            if (s == '?') s = c;
            else fits = (s == c);
        }
        if (fits) return p;
    }
    return n;
}

int main() {
    std::ifstream file("../input.txt");
    if (!file) {
        std::cerr << "Error opening ../input.txt\n";
        return 1;
    }

    std::size_t total = 0;
    std::string joined, line;
    while (std::getline(file, line)) {
        if (line.empty()) continue;
        total += shortestPeriod(line);
        joined += line;
    }

    std::cout << "Part 1: " << total << '\n';
    std::cout << "Part 2: " << shortestPeriod(joined) << '\n';
}
