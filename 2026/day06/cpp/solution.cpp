// Compile: g++ -std=c++20 -O2 -o solution solution.cpp

#include <algorithm>
#include <array>
#include <charconv>
#include <cmath>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <optional>
#include <queue>
#include <sstream>
#include <string>
#include <vector>

using Graph = std::vector<std::vector<int>>;
using Point = std::array<int, 2>;

Graph parseInput(const char* path) {
    std::ifstream file(path);
    if (!file) {
        std::cerr << "Error opening file: " << path << '\n';
        std::exit(1);
    }

    std::vector<std::pair<int, int>> edges;
    int maxId = 0;
    std::string line;
    while (std::getline(file, line)) {
        const char* p = line.data();
        const char* end = p + line.size();
        if (p == end) continue;

        int id = 0;
        p = std::from_chars(p, end, id).ptr + 1;  // skip '-'
        while (p < end) {
            int other = 0;
            p = std::from_chars(p, end, other).ptr;
            if (p < end) ++p;  // skip ','
            edges.emplace_back(id, other);
            maxId = std::max({maxId, id, other});
        }
    }

    Graph adj(maxId + 1);
    for (auto [a, b] : edges) {
        adj[a].push_back(b);
        adj[b].push_back(a);
    }
    for (auto& neighbors : adj) {
        std::ranges::sort(neighbors);
        const auto dup = std::ranges::unique(neighbors);
        neighbors.erase(dup.begin(), dup.end());
    }
    return adj;
}

std::vector<int> bfs(const Graph& adj, int source) {
    std::vector<int> dist(adj.size(), -1);
    std::queue<int> queue;
    dist[source] = 0;
    queue.push(source);
    while (!queue.empty()) {
        const int node = queue.front();
        queue.pop();
        for (int next : adj[node]) {
            if (dist[next] < 0) {
                dist[next] = dist[node] + 1;
                queue.push(next);
            }
        }
    }
    return dist;
}

// Lay the grid out in its own coordinates. A corner A is the origin and a
// second corner C, a side away, fixes the other axis: d(A)=x+y, d(C)=W-1-x+y.
struct Layout {
    int width;
    std::vector<Point> pos;
};

Layout unfold(const Graph& adj) {
    const int nodes = static_cast<int>(std::ranges::count_if(adj, [](const auto& n) { return !n.empty(); }));
    const int width = static_cast<int>(std::lround(std::sqrt(nodes)));

    std::vector<int> corners;
    for (int id = 1; id < static_cast<int>(adj.size()); ++id) {
        if (adj[id].empty()) continue;
        if (adj[id].size() == 2) corners.push_back(id);
    }

    const auto fromA = bfs(adj, corners.front());
    const int cornerC = *std::ranges::find_if(corners, [&](int id) { return fromA[id] == width - 1; });
    const auto fromC = bfs(adj, cornerC);

    Layout layout{width, std::vector<Point>(adj.size())};
    for (int id = 1; id < static_cast<int>(adj.size()); ++id) {
        if (adj[id].empty()) continue;
        const int y = (fromA[id] + fromC[id] - (width - 1)) / 2;
        layout.pos[id] = {fromA[id] - y, y};
    }
    return layout;
}

int part1(const Layout& layout) {
    const int mid = (layout.width - 1) / 2;
    const auto it = std::ranges::find(layout.pos, Point{mid, mid});
    return static_cast<int>(it - layout.pos.begin());
}

std::optional<Point> part2(const Layout& layout) {
    constexpr std::array<std::pair<int, Point>, 3> anchors{{{1, {47, 30}}, {2, {29, 59}}, {3, {56, 35}}}};
    constexpr int target = 2026;

    // Try each of the 8 rotations/reflections; the right one maps all anchors.
    for (int swap = 0; swap < 2; ++swap) {
        for (int signs = 0; signs < 4; ++signs) {
            const auto orient = [&](const Point& p) {
                Point q{swap ? p[1] : p[0], swap ? p[0] : p[1]};
                if (signs & 1) q[0] = -q[0];
                if (signs & 2) q[1] = -q[1];
                return q;
            };

            const Point first = orient(layout.pos[anchors[0].first]);
            const Point shift{anchors[0].second[0] - first[0], anchors[0].second[1] - first[1]};
            const auto place = [&](int id) {
                const Point q = orient(layout.pos[id]);
                return Point{q[0] + shift[0], q[1] + shift[1]};
            };

            if (std::ranges::all_of(anchors, [&](const auto& a) { return place(a.first) == a.second; })) {
                return place(target);
            }
        }
    }
    return std::nullopt;
}

int main() {
    const Layout layout = unfold(parseInput("../input.txt"));

    std::cout << "Part 1: " << part1(layout) << '\n';
    if (const auto p = part2(layout)) {
        std::cout << "Part 2: " << (*p)[0] << ',' << (*p)[1] << '\n';
    } else {
        std::cout << "Part 2: no orientation matches\n";
    }
}
