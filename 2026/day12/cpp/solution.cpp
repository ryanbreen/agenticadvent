// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <algorithm>
#include <array>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <map>
#include <queue>
#include <string>
#include <utility>
#include <vector>

using i64 = std::int64_t;

constexpr int kExpansions = 8;
constexpr i64 kUnreachable = -1;

enum Side { North, South, West, East };

struct Room {
    std::vector<std::string> plan;      // recursive mode
    std::vector<std::string> mundane;   // mundane mode
};

// A block is a room expanded some number of times. Only its boundary doors
// matter: `dist[a][b]` is the shortest walk from door a to door b inside it.
struct Door {
    Side side;
    i64 pos;  // cell offset along the block's side
};

struct Block {
    std::vector<Door> doors;
    std::vector<std::vector<i64>> dist;
};

using Rooms = std::map<char, Room>;
using Blocks = std::map<char, Block>;

Rooms parse(std::istream& in) {
    Rooms rooms;
    std::string line;
    char name = 0;
    std::vector<std::string> rows;
    const auto finish = [&] {
        if (name == 0) return;
        const auto half = rows.begin() + rows.size() / 2;
        rooms[name] = {{rows.begin(), half}, {half, rows.end()}};
        rows.clear();
    };
    while (std::getline(in, line)) {
        if (line.rfind("Room", 0) == 0) {
            finish();
            name = line[6];
        } else if (!line.empty()) {
            rows.push_back(line);
        }
    }
    finish();
    return rooms;
}

// Keeps only doors that connect to another door; the rest can never lie on a path.
Block prune(const std::vector<Door>& doors, const std::vector<std::vector<i64>>& dist) {
    std::vector<std::size_t> keep;
    for (std::size_t a = 0; a < doors.size(); ++a) {
        for (std::size_t b = 0; b < doors.size(); ++b) {
            if (a != b && dist[a][b] != kUnreachable) {
                keep.push_back(a);
                break;
            }
        }
    }
    Block block;
    for (const std::size_t a : keep) {
        block.doors.push_back(doors[a]);
        block.dist.emplace_back();
        for (const std::size_t b : keep) block.dist.back().push_back(dist[a][b]);
    }
    return block;
}

Block fromMundane(const std::vector<std::string>& grid) {
    const int n = static_cast<int>(grid.size());
    std::vector<Door> doors;
    std::vector<std::pair<int, int>> cells;
    for (int i = 0; i < n; ++i) {
        if (grid[0][i] == '.') { doors.push_back({North, i}); cells.emplace_back(0, i); }
        if (grid[n - 1][i] == '.') { doors.push_back({South, i}); cells.emplace_back(n - 1, i); }
        if (grid[i][0] == '.') { doors.push_back({West, i}); cells.emplace_back(i, 0); }
        if (grid[i][n - 1] == '.') { doors.push_back({East, i}); cells.emplace_back(i, n - 1); }
    }

    std::vector<std::vector<i64>> dist;
    for (const auto& [sr, sc] : cells) {
        std::vector<std::vector<i64>> seen(n, std::vector<i64>(n, kUnreachable));
        std::queue<std::pair<int, int>> frontier;
        seen[sr][sc] = 0;
        frontier.emplace(sr, sc);
        while (!frontier.empty()) {
            const auto [r, c] = frontier.front();
            frontier.pop();
            for (const auto& [dr, dc] : {std::pair{1, 0}, {-1, 0}, {0, 1}, {0, -1}}) {
                const int nr = r + dr;
                const int nc = c + dc;
                if (nr < 0 || nc < 0 || nr >= n || nc >= n) continue;
                if (grid[nr][nc] != '.' || seen[nr][nc] != kUnreachable) continue;
                seen[nr][nc] = seen[r][c] + 1;
                frontier.emplace(nr, nc);
            }
        }
        dist.emplace_back();
        for (const auto& [tr, tc] : cells) dist.back().push_back(seen[tr][tc]);
    }
    return prune(doors, dist);
}

// Replaces every room in `room.plan` by its (already computed) sub-block and
// solves the resulting grid of blocks. `span` is the cell width of one sub-block.
Block expand(const Room& room, const Blocks& sub, i64 span) {
    const int n = static_cast<int>(room.plan.size());
    const auto at = [&](int r, int c) -> const Block& { return sub.at(room.plan[r][c]); };

    std::vector<int> first(n * n + 1, 0);
    for (int cell = 0; cell < n * n; ++cell) {
        first[cell + 1] = first[cell] + static_cast<int>(at(cell / n, cell % n).doors.size());
    }

    using Edge = std::pair<int, i64>;
    std::vector<std::vector<Edge>> graph(first.back());
    std::vector<Door> boundary;
    std::vector<int> boundaryNode;

    const auto neighbourDoor = [&](int r, int c, const Door& door) -> int {
        static constexpr std::array<Side, 4> opposite{South, North, East, West};
        static constexpr std::array<std::pair<int, int>, 4> step{{{-1, 0}, {1, 0}, {0, -1}, {0, 1}}};
        const auto [dr, dc] = step[door.side];
        const int nr = r + dr;
        const int nc = c + dc;
        if (nr < 0 || nc < 0 || nr >= n || nc >= n) return -2;
        const auto& doors = at(nr, nc).doors;
        for (std::size_t d = 0; d < doors.size(); ++d) {
            if (doors[d].side == opposite[door.side] && doors[d].pos == door.pos) {
                return first[nr * n + nc] + static_cast<int>(d);
            }
        }
        return -1;
    };

    for (int r = 0; r < n; ++r) {
        for (int c = 0; c < n; ++c) {
            const Block& block = at(r, c);
            const int base = first[r * n + c];
            for (std::size_t a = 0; a < block.doors.size(); ++a) {
                const int node = base + static_cast<int>(a);
                for (std::size_t b = 0; b < block.doors.size(); ++b) {
                    if (a != b && block.dist[a][b] != kUnreachable) {
                        graph[node].emplace_back(base + static_cast<int>(b), block.dist[a][b]);
                    }
                }
                const Door& door = block.doors[a];
                const int other = neighbourDoor(r, c, door);
                if (other >= 0) {
                    graph[node].emplace_back(other, 1);
                } else if (other == -2) {
                    const i64 offset = (door.side == West || door.side == East ? r : c) * span;
                    boundary.push_back({door.side, offset + door.pos});
                    boundaryNode.push_back(node);
                }
            }
        }
    }

    std::vector<std::vector<i64>> dist;
    for (const int source : boundaryNode) {
        std::vector<i64> best(graph.size(), kUnreachable);
        using Item = std::pair<i64, int>;
        std::priority_queue<Item, std::vector<Item>, std::greater<>> queue;
        best[source] = 0;
        queue.emplace(0, source);
        while (!queue.empty()) {
            const auto [d, node] = queue.top();
            queue.pop();
            if (d != best[node]) continue;
            for (const auto& [next, cost] : graph[node]) {
                if (best[next] == kUnreachable || d + cost < best[next]) {
                    best[next] = d + cost;
                    queue.emplace(best[next], next);
                }
            }
        }
        dist.emplace_back();
        for (const int target : boundaryNode) dist.back().push_back(best[target]);
    }
    return prune(boundary, dist);
}

[[nodiscard]] i64 part1(const Rooms& rooms) {
    Blocks blocks;
    for (const auto& [name, room] : rooms) blocks[name] = fromMundane(room.mundane);

    i64 span = static_cast<i64>(rooms.begin()->second.plan.size());
    for (int level = 0; level <= kExpansions; ++level) {
        Blocks next;
        for (const auto& [name, room] : rooms) next[name] = expand(room, blocks, span);
        blocks = std::move(next);
        span *= static_cast<i64>(rooms.begin()->second.plan.size());
    }

    const Block& start = blocks.at('T');
    i64 best = kUnreachable;
    for (std::size_t a = 0; a < start.doors.size(); ++a) {
        for (std::size_t b = 0; b < start.doors.size(); ++b) {
            if (start.doors[a].side != West || start.doors[b].side != East) continue;
            const i64 d = start.dist[a][b];
            if (d != kUnreachable && (best == kUnreachable || d < best)) best = d;
        }
    }
    return best;
}

// The final day's second star is free; there is nothing to compute.
[[nodiscard]] constexpr int part2() { return 0; }

int main() {
    std::ifstream file("../input.txt");
    if (!file) {
        std::cerr << "Error opening input file\n";
        return 1;
    }
    const Rooms rooms = parse(file);

    std::cout << "Part 1: " << part1(rooms) << '\n';
    std::cout << "Part 2: " << part2() << '\n';
    return 0;
}
