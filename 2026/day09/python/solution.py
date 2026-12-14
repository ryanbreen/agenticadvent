from pathlib import Path

UP, RIGHT, DOWN, LEFT = range(4)
STEPS = ((-1, 0), (0, 1), (1, 0), (0, -1))
SHAPES = {
    "|": (UP, DOWN),
    "-": (LEFT, RIGHT),
    "F": (DOWN, RIGHT),
    "7": (DOWN, LEFT),
    "L": (UP, RIGHT),
    "J": (UP, LEFT),
}
COST = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}
SHAPE_BY_DIRS = {frozenset(dirs): shape for shape, dirs in SHAPES.items()}
UNKNOWN, OFF, ON = -1, 0, 1


class Contradiction(Exception):
    pass


class Board:
    """Each open tile has four edges (up/right/down/left) that are on or off.

    Every tile needs exactly two edges on, and the finished board must form a
    single loop. Propagation fixes forced edges; search covers the rest.
    """

    def __init__(self, rows):
        self.width = len(rows[0])
        self.rows = rows
        size = len(rows) * self.width
        self.open = [ch != "#" for row in rows for ch in row]
        self.tiles = sum(self.open)
        self.neighbor = [[-1] * 4 for _ in range(size)]
        for i in range(size):
            if not self.open[i]:
                continue
            r, c = divmod(i, self.width)
            for d, (dr, dc) in enumerate(STEPS):
                if 0 <= r + dr < len(rows) and 0 <= c + dc < self.width:
                    j = i + dr * self.width + dc
                    if self.open[j]:
                        self.neighbor[i][d] = j
        self.state = [[UNKNOWN if j >= 0 else OFF for j in nbrs] for nbrs in self.neighbor]
        self.far_end = list(range(size))  # path endpoint partner, for loop detection
        self.edges_on = 0
        self.trail = []
        self.pending = []

    def set_edge(self, i, d, value):
        current = self.state[i][d]
        if current == value:
            return
        if current != UNKNOWN:
            raise Contradiction
        j = self.neighbor[i][d]
        back = (d + 2) % 4
        self.state[i][d] = self.state[j][back] = value
        self.trail.append(("edge", i, d, j, back))
        if value == ON:
            self.join(i, j)
        self.pending += (i, j)

    def join(self, u, v):
        a, b = self.far_end[u], self.far_end[v]
        self.edges_on += 1
        closing = a == v
        self.trail.append(("join", a, b, self.far_end[a], self.far_end[b], closing))
        if closing:
            if self.edges_on != self.tiles:
                raise Contradiction
            return
        self.far_end[a], self.far_end[b] = b, a

    def undo_to(self, mark):
        self.pending.clear()
        while len(self.trail) > mark:
            entry = self.trail.pop()
            if entry[0] == "edge":
                _, i, d, j, back = entry
                self.state[i][d] = self.state[j][back] = UNKNOWN
            else:
                _, a, b, old_a, old_b, closing = entry
                self.edges_on -= 1
                if not closing:
                    self.far_end[a], self.far_end[b] = old_a, old_b

    def propagate(self):
        while self.pending:
            i = self.pending.pop()
            edges = self.state[i]
            on = edges.count(ON)
            unknown = edges.count(UNKNOWN)
            if on > 2 or on + unknown < 2:
                raise Contradiction
            if unknown and (on == 2 or on + unknown == 2):
                value = OFF if on == 2 else ON
                for d, edge in enumerate(edges):
                    if edge == UNKNOWN:
                        self.set_edge(i, d, value)

    def seed(self):
        for i, tile in enumerate(self.open):
            if not tile:
                continue
            shape = self.rows[i // self.width][i % self.width]
            if shape in SHAPES:
                for d in range(4):
                    self.set_edge(i, d, ON if d in SHAPES[shape] else OFF)
            self.pending.append(i)
        self.propagate()

    def total(self):
        total = 0
        for i, tile in enumerate(self.open):
            if tile:
                dirs = frozenset(d for d, edge in enumerate(self.state[i]) if edge == ON)
                if len(dirs) == 2:
                    r, c = divmod(i, self.width)
                    total += COST[SHAPE_BY_DIRS[dirs]] * (1 + r + 1000 * c)
        return total

    def next_choice(self):
        """Pick an undecided edge on the most constrained tile."""
        best, best_key = None, None
        for i, tile in enumerate(self.open):
            if not tile:
                continue
            edges = self.state[i]
            unknown = edges.count(UNKNOWN)
            if unknown:
                key = (unknown, -edges.count(ON))
                if best_key is None or key < best_key:
                    best, best_key = i, key
        if best is None:
            return None
        return best, self.state[best].index(UNKNOWN)

    def solve(self):
        """Depth-first search for the loop; returns its print time or None."""
        choice = self.next_choice()
        if choice is None:
            return self.total() if self.edges_on == self.tiles else None
        i, d = choice
        for value in (ON, OFF):
            mark = len(self.trail)
            try:
                self.set_edge(i, d, value)
                self.propagate()
                result = self.solve()
            except Contradiction:
                result = None
            self.undo_to(mark)
            if result is not None:
                return result
        return None


def main():
    rows = (Path(__file__).parent.parent / "input.txt").read_text().split()
    board = Board(rows)
    board.seed()
    print(f"Part 1: {board.total()}")
    print(f"Part 2: {board.solve()}")


if __name__ == "__main__":
    main()
