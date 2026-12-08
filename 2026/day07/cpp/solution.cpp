// Compile: g++ -std=c++17 -O2 -o solution solution.cpp

#include <algorithm>
#include <cmath>
#include <fstream>
#include <iostream>
#include <map>
#include <optional>
#include <sstream>
#include <string>
#include <unordered_map>
#include <vector>

struct Vec {
    double x = 0;
    double y = 0;

    Vec operator+(Vec o) const { return {x + o.x, y + o.y}; }
    Vec operator-(Vec o) const { return {x - o.x, y - o.y}; }
    Vec operator*(double k) const { return {x * k, y * k}; }
};

// One instruction. "X is at P" is stored as an offset from the origin (named "").
struct Rule {
    bool between = false;
    std::string target;
    std::string a, b;  // Offset: a is the base; Between: a and b are the ends
    Vec value;         // Offset only
};

// "123,456" or "+17,-161"
Vec parseVec(const std::string& s) {
    const auto comma = s.find(',');
    return {std::stod(s.substr(0, comma)), std::stod(s.substr(comma + 1))};
}

std::vector<Rule> parseInput(const std::string& filename) {
    std::vector<Rule> rules;
    std::ifstream file(filename);
    if (!file) {
        std::cerr << "Error opening file: " << filename << '\n';
        return rules;
    }

    std::string line;
    while (std::getline(file, line)) {
        std::istringstream in(line);
        std::string is, first, second;
        Rule rule;
        if (!(in >> rule.target >> is >> first >> second)) continue;

        if (first == "at") {
            rule.value = parseVec(second);
        } else if (first == "between") {
            std::string conjunction;
            if (!(in >> conjunction >> rule.b)) continue;
            rule.between = true;
            rule.a = second;
        } else {
            rule.value = parseVec(first);
            if (!(in >> rule.a)) continue;
        }
        rules.push_back(std::move(rule));
    }
    return rules;
}

// Locations are grouped into components whose members have known positions relative to one another
// (a weighted union-find). The component holding the origin has absolute positions.
class Plan {
public:
    Plan() { id(""); }

    std::size_t id(const std::string& name) {
        const auto [it, added] = ids_.emplace(name, parent_.size());
        if (added) {
            parent_.push_back(parent_.size());
            toParent_.push_back({});
        }
        return it->second;
    }

    // Asserts position(p) - position(q) == d. Returns false if p and q were already related.
    bool relate(const std::string& p, const std::string& q, Vec d) {
        const auto [rp, op] = find(id(p));
        const auto [rq, oq] = find(id(q));
        if (rp == rq) return false;
        parent_[rp] = rq;
        toParent_[rp] = oq + d - op;
        return true;
    }

    // Root of p's component, and p's offset from it.
    std::pair<std::size_t, Vec> locate(const std::string& p) { return find(id(p)); }

private:
    std::pair<std::size_t, Vec> find(std::size_t n) {
        if (parent_[n] == n) return {n, {}};
        const auto [root, offset] = find(parent_[n]);
        parent_[n] = root;
        toParent_[n] = toParent_[n] + offset;
        return {root, toParent_[n]};
    }

    std::unordered_map<std::string, std::size_t> ids_;
    std::vector<std::size_t> parent_;
    std::vector<Vec> toParent_;
};

// sum(coefficient * position) == constant, where the coefficients sum to zero. Between rules,
// and pairs of rules that give one location two definitions, become constraints of this kind.
struct Constraint {
    std::map<std::string, double> terms;
    Vec constant;
};

std::vector<Constraint> buildConstraints(const std::vector<Rule>& rules) {
    std::vector<Constraint> out;
    std::unordered_map<std::string, std::vector<const Rule*>> byTarget;
    for (const Rule& r : rules) byTarget[r.target].push_back(&r);

    // 2*target == a + b, rewritten with the target substituted by its other definition if any.
    const auto between = [](const Rule& r, const std::string& target, double scale) {
        Constraint c;
        c.terms[target] += 2 * scale;
        c.terms[r.a] -= scale;
        c.terms[r.b] -= scale;
        return c;
    };

    for (const Rule& r : rules) {
        if (r.between) out.push_back(between(r, r.target, 1));
    }
    for (const auto& [target, group] : byTarget) {
        for (std::size_t i = 0; i < group.size(); ++i) {
            for (std::size_t j = i + 1; j < group.size(); ++j) {
                const Rule& r = *group[i];
                const Rule& s = *group[j];
                if (!r.between && !s.between) continue;  // offsets merge directly
                Constraint c;
                if (r.between && s.between) {
                    c.terms[r.a] += 1;
                    c.terms[r.b] += 1;
                    c.terms[s.a] -= 1;
                    c.terms[s.b] -= 1;
                } else {
                    const Rule& off = r.between ? s : r;
                    const Rule& mid = r.between ? r : s;
                    // target == off.a + off.value, and 2*target == mid.a + mid.b
                    c.terms[off.a] += 2;
                    c.terms[mid.a] -= 1;
                    c.terms[mid.b] -= 1;
                    c.constant = off.value * -2.0;
                }
                out.push_back(std::move(c));
            }
        }
    }
    return out;
}

using Anchored = std::unordered_map<std::size_t, Vec>;

// Gaussian elimination over the components' unknown positions: every constraint is one linear
// equation in them. Returns the position of each component that the equations pin down exactly.
Anchored anchor(Plan& plan, const std::vector<Constraint>& constraints) {
    std::unordered_map<std::size_t, std::size_t> column;
    const auto columnOf = [&column](std::size_t root) {
        return column.emplace(root, column.size()).first->second;
    };

    struct Row {
        std::map<std::size_t, double> coeff;
        Vec rhs;
    };
    std::vector<Row> rows;
    for (const Constraint& c : constraints) {
        Row row{{}, c.constant};
        for (const auto& [name, k] : c.terms) {
            const auto [root, offset] = plan.locate(name);
            row.coeff[columnOf(root)] += k;
            row.rhs = row.rhs - offset * k;
        }
        rows.push_back(std::move(row));
    }

    constexpr double eps = 1e-9;
    std::vector<std::size_t> pivotRow(column.size(), rows.size());
    std::size_t next = 0;
    for (std::size_t col = 0; col < column.size() && next < rows.size(); ++col) {
        std::size_t best = next;
        for (std::size_t r = next; r < rows.size(); ++r) {
            const double mag = std::abs(rows[r].coeff[col]);
            if (mag > std::abs(rows[best].coeff[col])) best = r;
        }
        if (std::abs(rows[best].coeff[col]) < eps) continue;
        std::swap(rows[next], rows[best]);
        Row& pivot = rows[next];
        const double scale = 1.0 / pivot.coeff[col];
        for (auto& [c, v] : pivot.coeff) v *= scale;
        pivot.rhs = pivot.rhs * scale;
        for (std::size_t r = 0; r < rows.size(); ++r) {
            if (r == next || std::abs(rows[r].coeff[col]) < eps) continue;
            const double f = rows[r].coeff[col];
            for (const auto& [c, v] : pivot.coeff) rows[r].coeff[c] -= f * v;
            rows[r].rhs = rows[r].rhs - pivot.rhs * f;
        }
        pivotRow[col] = next++;
    }

    Anchored result;
    for (const auto& [root, col] : column) {
        if (pivotRow[col] == rows.size()) continue;
        const Row& row = rows[pivotRow[col]];
        bool exact = true;
        for (const auto& [c, v] : row.coeff) exact &= c == col || std::abs(v) < eps;
        if (exact) result[root] = row.rhs;
    }
    return result;
}

// Groups locations by their known relative positions, then solves for the groups' placement.
struct Solution {
    Plan plan;
    Anchored anchored;

    std::optional<Vec> position(const std::string& name) {
        const auto [root, offset] = plan.locate(name);
        const auto it = anchored.find(root);
        if (it == anchored.end()) return std::nullopt;
        return it->second + offset;
    }
};

Solution solve(const std::vector<Rule>& rules) {
    Solution sol;
    Plan& plan = sol.plan;
    std::map<std::pair<std::string, std::string>, std::string> midpoints;
    for (const Rule& r : rules) {
        if (!r.between) {
            plan.relate(r.target, r.a, r.value);
        } else {
            // Two locations halfway between the same pair are the same place.
            const auto ends = std::minmax(r.a, r.b);
            const auto [it, added] = midpoints.emplace(std::pair{ends.first, ends.second}, r.target);
            if (!added) plan.relate(r.target, it->second, {});
        }
    }

    auto constraints = buildConstraints(rules);
    constraints.push_back({{{"", 1.0}}, {}});  // the origin sits at 0,0
    sol.anchored = anchor(plan, constraints);
    return sol;
}

std::string answer(Solution& sol, const std::string& name) {
    const auto p = sol.position(name);
    if (!p) return "unresolved";
    return std::to_string(std::llround(p->x)) + "," + std::to_string(std::llround(p->y));
}

int main() {
    Solution sol = solve(parseInput("../input.txt"));
    std::cout << "Part 1: " << answer(sol, "SHOVEL") << '\n';
    std::cout << "Part 2: " << answer(sol, "X") << '\n';
}
