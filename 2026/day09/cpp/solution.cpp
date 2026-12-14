// Compile: g++ -std=c++20 -O2 -o solution solution.cpp

#include <array>
#include <bit>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <numeric>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace {

// Directions as bit flags.
constexpr unsigned N = 1, S = 2, E = 4, W = 8;
constexpr std::array<unsigned, 4> kDirs = {N, S, E, W};

constexpr unsigned opposite(unsigned d) { return ((d & (N | E)) << 1) | ((d & (S | W)) >> 1); }

// Trace shapes, indexed 0..5, in the order of kGlyphs.
constexpr std::string_view kGlyphs = "|-F7LJ";
constexpr std::array<unsigned, 6> kShapeDirs = {N | S, E | W, S | E, S | W, N | E, N | W};
constexpr std::array<unsigned, 6> kShapeCost = {2, 3, 5, 7, 11, 13};
constexpr std::uint8_t kAnyShape = 0b111111;

// For a set of still-possible shapes: which directions some shape uses (may)
// and which every shape uses (must).
struct Reach {
    std::array<std::uint8_t, 64> may{};
    std::array<std::uint8_t, 64> must{};
};

constexpr Reach makeReach() {
    Reach reach;
    for (unsigned mask = 1; mask < 64; ++mask) {
        unsigned any = 0, all = 15;
        for (unsigned s = 0; s < 6; ++s) {
            if (mask >> s & 1) {
                any |= kShapeDirs[s];
                all &= kShapeDirs[s];
            }
        }
        reach.may[mask] = static_cast<std::uint8_t>(any);
        reach.must[mask] = static_cast<std::uint8_t>(all);
    }
    return reach;
}
constexpr Reach kReach = makeReach();

// Each cell holds a bitmask of the shapes it could still be; walls (obstructions
// and the padding border) hold 0, which neither offers nor demands connections.
class Mainboard {
public:
    explicit Mainboard(const std::vector<std::string>& rows)
        : height_(static_cast<int>(rows.size())),
          width_(static_cast<int>(rows.front().size())),
          stride_(width_ + 2),
          cells_(static_cast<std::size_t>(stride_) * (height_ + 2), 0) {
        for (int r = 0; r < height_; ++r) {
            for (int c = 0; c < width_; ++c) {
                const char glyph = rows[r][c];
                if (glyph == '#') continue;
                const auto known = kGlyphs.find(glyph);
                cells_[index(r, c)] = known == std::string_view::npos
                                          ? kAnyShape
                                          : static_cast<std::uint8_t>(1U << known);
                ++openCells_;
            }
        }
    }

    // Deduce everything that follows from the local constraints alone.
    bool deduceAll() {
        std::vector<int> work;
        for (int i = 0; i < static_cast<int>(cells_.size()); ++i) {
            if (cells_[i]) work.push_back(i);
        }
        return propagate(std::move(work));
    }

    // Total print time of the cells whose shape is already settled.
    std::uint64_t printTime() const {
        std::uint64_t total = 0;
        for (int r = 0; r < height_; ++r) {
            for (int c = 0; c < width_; ++c) {
                const std::uint8_t mask = cells_[index(r, c)];
                if (std::popcount(mask) != 1) continue;
                const std::uint64_t factor = 1 + r + 1000ULL * c;
                total += kShapeCost[std::countr_zero(mask)] * factor;
            }
        }
        return total;
    }

    // Search for a fully settled board forming one closed loop.
    std::optional<Mainboard> completeLoop() const {
        if (hasPrematureLoop()) return std::nullopt;
        for (int i = 0; i < static_cast<int>(cells_.size()); ++i) {
            if (std::popcount(cells_[i]) < 2) continue;
            for (unsigned s = 0; s < 6; ++s) {
                if (!(cells_[i] >> s & 1)) continue;
                Mainboard guess = *this;
                guess.cells_[i] = static_cast<std::uint8_t>(1U << s);
                if (!guess.propagate(guess.neighbours(i))) continue;
                if (auto solved = guess.completeLoop()) return solved;
            }
            return std::nullopt;
        }
        return *this;
    }

private:
    int index(int r, int c) const { return (r + 1) * stride_ + c + 1; }

    int step(unsigned dir) const {
        switch (dir) {
            case N: return -stride_;
            case S: return stride_;
            case E: return 1;
            default: return -1;
        }
    }

    std::vector<int> neighbours(int i) const {
        std::vector<int> result;
        for (const unsigned d : kDirs) {
            if (cells_[i + step(d)]) result.push_back(i + step(d));
        }
        return result;
    }

    // Shapes of cell i that agree with what its neighbours can still offer.
    std::uint8_t compatible(int i) const {
        std::uint8_t keep = 0;
        for (unsigned s = 0; s < 6; ++s) {
            if (!(cells_[i] >> s & 1)) continue;
            bool fits = true;
            for (const unsigned d : kDirs) {
                const std::uint8_t other = cells_[i + step(d)];
                const unsigned back = opposite(d);
                const bool connects = kShapeDirs[s] & d;
                fits &= connects ? (kReach.may[other] & back) != 0
                                 : (kReach.must[other] & back) == 0;
            }
            if (fits) keep |= static_cast<std::uint8_t>(1U << s);
        }
        return keep;
    }

    // Narrow cells until nothing changes; false on a contradiction.
    bool propagate(std::vector<int> work) {
        while (!work.empty()) {
            const int i = work.back();
            work.pop_back();
            const std::uint8_t keep = compatible(i);
            if (keep == 0) return false;
            if (keep == cells_[i]) continue;
            cells_[i] = keep;
            for (const int n : neighbours(i)) work.push_back(n);
        }
        return true;
    }

    // True when settled traces already close a loop that misses some trace.
    bool hasPrematureLoop() const {
        std::vector<int> parent(cells_.size());
        std::iota(parent.begin(), parent.end(), 0);
        std::vector<int> size(cells_.size(), 1);
        const auto find = [&](int x) {
            while (parent[x] != x) x = parent[x] = parent[parent[x]];
            return x;
        };
        for (int i = 0; i < static_cast<int>(cells_.size()); ++i) {
            if (std::popcount(cells_[i]) != 1) continue;
            const unsigned dirs = kShapeDirs[std::countr_zero(cells_[i])];
            for (const unsigned d : {E, S}) {
                const int j = i + step(d);
                if (!(dirs & d) || std::popcount(cells_[j]) != 1) continue;
                const int a = find(i), b = find(j);
                if (a == b) {
                    if (size[a] != openCells_) return true;
                    continue;
                }
                parent[a] = b;
                size[b] += size[a];
            }
        }
        return false;
    }

    int height_, width_, stride_;
    std::vector<std::uint8_t> cells_;
    int openCells_ = 0;
};

std::vector<std::string> readRows(const std::string& path) {
    std::ifstream file(path);
    std::vector<std::string> rows;
    for (std::string line; std::getline(file, line);) {
        if (!line.empty()) rows.push_back(line);
    }
    return rows;
}

}  // namespace

int main() {
    const auto rows = readRows("../input.txt");
    if (rows.empty()) {
        std::cerr << "Error reading ../input.txt\n";
        return 1;
    }

    Mainboard board(rows);
    if (!board.deduceAll()) {
        std::cerr << "Inconsistent mainboard\n";
        return 1;
    }
    std::cout << "Part 1: " << board.printTime() << '\n';

    const auto repaired = board.completeLoop();
    if (!repaired) {
        std::cerr << "No single loop exists\n";
        return 1;
    }
    std::cout << "Part 2: " << repaired->printTime() << '\n';
}
