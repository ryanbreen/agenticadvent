// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <algorithm>
#include <array>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <limits>
#include <optional>
#include <queue>
#include <string>
#include <unordered_set>
#include <vector>

namespace {

constexpr int kMaxRobots = 16;
constexpr int kUnreachable = std::numeric_limits<int>::max() / 4;

using Cell = std::uint16_t;
using Positions = std::array<Cell, kMaxRobots>;

struct Region {
    int width = 0;
    int height = 0;
    std::vector<bool> open;       // walkable (path, robot start or shelter)
    std::vector<Cell> robots;     // sorted start cells
    std::vector<Cell> shelters;   // sorted shelter cells
};

std::vector<Region> parseRegions(const std::string& filename) {
    std::ifstream file(filename);
    if (!file) {
        std::cerr << "Error opening file: " << filename << '\n';
        return {};
    }

    std::vector<Region> regions;
    std::vector<std::string> rows;
    const auto flush = [&] {
        if (rows.empty()) return;
        Region region;
        region.height = static_cast<int>(rows.size());
        region.width = static_cast<int>(rows.front().size());
        region.open.assign(static_cast<std::size_t>(region.width) * region.height, false);
        for (int r = 0; r < region.height; ++r) {
            for (int c = 0; c < region.width; ++c) {
                const char ch = rows[r][c];
                const auto cell = static_cast<Cell>(r * region.width + c);
                region.open[cell] = ch != '#';
                if (ch == '@') region.robots.push_back(cell);
                if (ch == 'S') region.shelters.push_back(cell);
            }
        }
        regions.push_back(std::move(region));
        rows.clear();
    };

    std::string line;
    while (std::getline(file, line)) {
        if (line.empty()) {
            flush();
        } else {
            rows.push_back(line);
        }
    }
    flush();
    return regions;
}

// Offsets for up, down, left, right as (row delta, column delta).
constexpr std::array<std::pair<int, int>, 4> kDirections{{{-1, 0}, {1, 0}, {0, -1}, {0, 1}}};

// Walking distance from the nearest of `sources` to every cell.
std::vector<int> bfsDistances(const Region& region, const std::vector<Cell>& sources) {
    std::vector<int> dist(region.open.size(), kUnreachable);
    std::queue<Cell> queue;
    for (const Cell source : sources) {
        dist[source] = 0;
        queue.push(source);
    }
    while (!queue.empty()) {
        const Cell cur = queue.front();
        queue.pop();
        const int row = cur / region.width;
        const int col = cur % region.width;
        for (const auto [dr, dc] : kDirections) {
            const int nr = row + dr;
            const int nc = col + dc;
            if (nr < 0 || nr >= region.height || nc < 0 || nc >= region.width) continue;
            const auto next = static_cast<Cell>(nr * region.width + nc);
            if (!region.open[next] || dist[next] != kUnreachable) continue;
            dist[next] = dist[cur] + 1;
            queue.push(next);
        }
    }
    return dist;
}

// Cheapest way to send every robot to its own shelter, moving robots one at a time.
long long minIndividualMoves(const Region& region) {
    const std::size_t n = region.robots.size();
    std::vector<std::vector<int>> cost(n);
    for (std::size_t i = 0; i < n; ++i) {
        const auto dist = bfsDistances(region, {region.robots[i]});
        for (const Cell shelter : region.shelters) cost[i].push_back(dist[shelter]);
    }

    // best[mask]: cheapest assignment of the first popcount(mask) robots to the shelters in mask.
    std::vector<long long> best(std::size_t{1} << n, kUnreachable);
    best[0] = 0;
    for (std::size_t mask = 0; mask < best.size(); ++mask) {
        if (best[mask] >= kUnreachable) continue;
        const auto robot = static_cast<std::size_t>(__builtin_popcountll(mask));
        if (robot >= n) continue;
        for (std::size_t s = 0; s < n; ++s) {
            if (mask & (std::size_t{1} << s)) continue;
            auto& slot = best[mask | (std::size_t{1} << s)];
            slot = std::min(slot, best[mask] + cost[robot][s]);
        }
    }
    return best.back();
}

struct PositionsHash {
    std::size_t operator()(const Positions& p) const noexcept {
        std::uint64_t h = 1469598103934665603ULL;
        for (const Cell c : p) {
            h = (h ^ c) * 1099511628211ULL;
        }
        return static_cast<std::size_t>(h);
    }
};

// Applies one broadcast instruction; robots keep their sorted order within `state`.
Positions broadcast(const Region& region, const Positions& state, std::size_t count,
                    int direction, std::vector<char>& occupied) {
    const auto [dr, dc] = kDirections[direction];
    const int delta = dr * region.width + dc;
    Positions next = state;
    for (std::size_t i = 0; i < count; ++i) occupied[state[i]] = 1;

    // Visit the robot at the front of the motion first so that a column of robots moves together.
    const bool ascending = delta < 0;
    for (std::size_t k = 0; k < count; ++k) {
        const std::size_t i = ascending ? k : count - 1 - k;
        const Cell cur = state[i];
        const int row = cur / region.width + dr;
        const int col = cur % region.width + dc;
        if (row < 0 || row >= region.height || col < 0 || col >= region.width) continue;
        const auto target = static_cast<Cell>(row * region.width + col);
        if (!region.open[target] || occupied[target]) continue;
        occupied[cur] = 0;
        occupied[target] = 1;
        next[i] = target;
    }

    for (std::size_t i = 0; i < count; ++i) occupied[next[i]] = 0;
    std::sort(next.begin(), next.begin() + static_cast<std::ptrdiff_t>(count));
    return next;
}

// Fewest broadcast instructions that leave every robot on a shelter simultaneously.
// Iterative deepening over a breadth-first search: a state is dropped once the steps taken plus
// the farthest robot's walk to its nearest shelter (a lower bound) exceed the current limit.
std::optional<int> minBroadcastMoves(const Region& region) {
    const std::size_t count = region.robots.size();
    Positions start{};
    std::copy(region.robots.begin(), region.robots.end(), start.begin());
    Positions goal{};
    std::copy(region.shelters.begin(), region.shelters.end(), goal.begin());
    if (start == goal) return 0;

    const auto toShelter = bfsDistances(region, region.shelters);
    const auto lowerBound = [&](const Positions& state) {
        int worst = 0;
        for (std::size_t i = 0; i < count; ++i) worst = std::max(worst, toShelter[state[i]]);
        return worst;
    };

    std::vector<char> occupied(region.open.size(), 0);
    for (int limit = lowerBound(start); limit < kUnreachable; ++limit) {
        std::unordered_set<Positions, PositionsHash> seen{start};
        std::vector<Positions> frontier{start};
        bool pruned = false;
        for (int steps = 1; steps <= limit && !frontier.empty(); ++steps) {
            std::vector<Positions> next;
            for (const Positions& state : frontier) {
                for (int dir = 0; dir < 4; ++dir) {
                    Positions moved = broadcast(region, state, count, dir, occupied);
                    if (moved == goal) return steps;
                    if (steps + lowerBound(moved) > limit) {
                        pruned = true;
                    } else if (seen.insert(moved).second) {
                        next.push_back(moved);
                    }
                }
            }
            frontier = std::move(next);
        }
        if (!pruned && frontier.empty()) return std::nullopt;
    }
    return std::nullopt;
}

}  // namespace

int main() {
    auto regions = parseRegions("../input.txt");
    for (auto& region : regions) {
        std::sort(region.robots.begin(), region.robots.end());
        std::sort(region.shelters.begin(), region.shelters.end());
    }

    long long part1 = 1;
    long long part2 = 1;
    for (const Region& region : regions) {
        part1 *= minIndividualMoves(region);
        part2 *= minBroadcastMoves(region).value_or(0);
    }

    std::cout << "Part 1: " << part1 << '\n';
    std::cout << "Part 2: " << part2 << '\n';
    return 0;
}
