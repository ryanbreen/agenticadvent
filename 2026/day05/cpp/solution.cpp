// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <array>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

constexpr int kLimit = 10000;  // screen shows at most four digits

enum class Kind { Append, Multiply, Divide, Replace, Octal, Backspace };

struct Button {
    Kind kind;
    int a = 0;
    int b = 0;
};

std::vector<Button> parseButtons(const std::string& path) {
    std::ifstream file(path);
    if (!file) {
        std::cerr << "Error opening file: " << path << '\n';
        return {};
    }
    std::vector<Button> buttons;
    std::string token;
    while (file >> token) {
        const std::string body = token.substr(1, token.size() - 2);
        if (body == "oct") {
            buttons.push_back({Kind::Octal});
        } else if (body == "bksp") {
            buttons.push_back({Kind::Backspace});
        } else if (const auto arrow = body.find("->"); arrow != std::string::npos) {
            buttons.push_back({Kind::Replace, std::stoi(body.substr(0, arrow)),
                               std::stoi(body.substr(arrow + 2))});
        } else if (body[0] == '*') {
            buttons.push_back({Kind::Multiply, std::stoi(body.substr(1))});
        } else if (body[0] == '/') {
            buttons.push_back({Kind::Divide, std::stoi(body.substr(1))});
        } else {
            buttons.push_back({Kind::Append, std::stoi(body)});
        }
    }
    return buttons;
}


// Applies a button; returns the new value, or v if the button does nothing.
int press(const Button& btn, int v) {
    long long r = v;
    switch (btn.kind) {
        case Kind::Append:
            r = v == 0 ? btn.a : std::stoll(std::to_string(v) + std::to_string(btn.a));
            break;
        case Kind::Multiply:
            r = static_cast<long long>(v) * btn.a;
            break;
        case Kind::Divide:
            r = v / btn.a;
            break;
        case Kind::Replace: {
            const std::string from = std::to_string(btn.a);
            const std::string to = std::to_string(btn.b);
            std::string out;
            for (const char c : std::to_string(v)) {
                if (std::string(1, c) == from) out += to;
                else out += c;
            }
            r = std::stoll(out);
            break;
        }
        case Kind::Octal: {
            std::ostringstream os;
            os << std::oct << v;
            r = std::stoll(os.str());
            break;
        }
        case Kind::Backspace:
            r = v / 10;
            break;
    }
    return r >= kLimit ? v : static_cast<int>(r);
}

int64_t sumOf(const std::array<bool, kLimit>& seen) {
    int64_t total = 0;
    for (int v = 0; v < kLimit; ++v) {
        if (seen[v]) total += v;
    }
    return total;
}

int64_t part1(const std::vector<Button>& buttons) {
    std::array<bool, kLimit> seen{};
    std::vector<int> frontier{0};
    seen[0] = true;
    for (int step = 0; step < 3; ++step) {
        std::vector<int> next;
        for (const int v : frontier) {
            for (const auto& btn : buttons) {
                const int n = press(btn, v);
                if (!seen[n]) {
                    seen[n] = true;
                    next.push_back(n);
                }
            }
        }
        frontier = std::move(next);
    }
    return sumOf(seen);
}

int64_t part2(const std::vector<Button>& buttons) {
    std::array<bool, kLimit> seen{};
    std::vector<int> stack{0};
    seen[0] = true;
    while (!stack.empty()) {
        const int v = stack.back();
        stack.pop_back();
        for (const auto& btn : buttons) {
            const int n = press(btn, v);
            if (!seen[n]) {
                seen[n] = true;
                stack.push_back(n);
            }
        }
    }
    return sumOf(seen);
}

int main() {
    const auto buttons = parseButtons("../input.txt");
    std::cout << "Part 1: " << part1(buttons) << '\n';
    std::cout << "Part 2: " << part2(buttons) << '\n';
    return 0;
}
