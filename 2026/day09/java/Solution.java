import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;

public class Solution {
    private static final int RIGHT = 0, DOWN = 1, LEFT = 2, UP = 3;
    private static final int[] DR = {0, 1, 0, -1};
    private static final int[] DC = {1, 0, -1, 0};
    private static final byte UNKNOWN = 0, YES = 1, NO = 2;

    // Shapes as direction bitmasks: bit d set when the trace connects in direction d.
    private static final String SHAPES = "|-F7LJ";
    private static final int[] MASKS = {
        1 << DOWN | 1 << UP, 1 << RIGHT | 1 << LEFT, 1 << DOWN | 1 << RIGHT,
        1 << DOWN | 1 << LEFT, 1 << UP | 1 << RIGHT, 1 << UP | 1 << LEFT};
    private static final int[] COST = {2, 3, 5, 7, 11, 13};

    private final int h, w;
    private final byte[] grid;
    private final int traceCount;

    /** Edge states (right and down edge per cell), plus open path ends when tracking loops. */
    private static final class State {
        byte[] edges;
        int[] otherEnd;
        int[] pathLen;
        int[] stack = new int[64];
        int size;

        State copy() {
            State s = new State();
            s.edges = edges.clone();
            s.otherEnd = otherEnd == null ? null : otherEnd.clone();
            s.pathLen = pathLen == null ? null : pathLen.clone();
            return s;
        }

        void push(int cell) {
            if (size == stack.length) stack = Arrays.copyOf(stack, size * 2);
            stack[size++] = cell;
        }
    }

    private Solution(List<String> lines) {
        h = lines.size();
        w = lines.get(0).length();
        grid = new byte[h * w];
        int traces = 0;
        for (int r = 0; r < h; r++) {
            for (int c = 0; c < w; c++) {
                grid[r * w + c] = (byte) lines.get(r).charAt(c);
                if (grid[r * w + c] != '#') traces++;
            }
        }
        traceCount = traces;
    }

    private int neighbor(int cell, int d) {
        int r = cell / w + DR[d], c = cell % w + DC[d];
        return r < 0 || c < 0 || r >= h || c >= w ? -1 : r * w + c;
    }

    private int edgeIndex(int cell, int d) {
        return switch (d) {
            case RIGHT -> cell * 2;
            case DOWN -> cell * 2 + 1;
            case LEFT -> (cell - 1) * 2;
            default -> (cell - w) * 2 + 1;
        };
    }

    private byte edge(State s, int cell, int d) {
        return neighbor(cell, d) < 0 ? NO : s.edges[edgeIndex(cell, d)];
    }

    private int count(State s, int cell, byte value) {
        int n = 0;
        for (int d = 0; d < 4; d++) if (edge(s, cell, d) == value) n++;
        return n;
    }

    /** Sets an edge, returning false on contradiction. Merges path ends when loops are tracked. */
    private boolean set(State s, int cell, int d, byte value) {
        int nb = neighbor(cell, d);
        if (nb < 0) return value == NO;
        int e = edgeIndex(cell, d);
        if (s.edges[e] != UNKNOWN) return s.edges[e] == value;
        if (value == YES) {
            if (count(s, cell, YES) >= 2 || count(s, nb, YES) >= 2) return false;
            if (s.otherEnd != null) {
                int a = s.otherEnd[cell], b = s.otherEnd[nb];
                if (a == nb) {
                    if (s.pathLen[cell] != traceCount) return false;
                } else {
                    int len = s.pathLen[cell] + s.pathLen[nb];
                    s.otherEnd[a] = b;
                    s.otherEnd[b] = a;
                    s.pathLen[a] = len;
                    s.pathLen[b] = len;
                }
            }
        }
        s.edges[e] = value;
        s.push(cell);
        s.push(nb);
        return true;
    }

    /** Forces the edges of every cell that has exactly two open choices left. */
    private boolean propagate(State s) {
        while (s.size > 0) {
            int cell = s.stack[--s.size];
            if (grid[cell] == '#') continue;
            int yes = count(s, cell, YES), unknown = count(s, cell, UNKNOWN);
            if (yes > 2 || yes + unknown < 2) return false;
            if (unknown == 0) continue;
            byte forced = yes == 2 ? NO : yes + unknown == 2 ? YES : UNKNOWN;
            if (forced == UNKNOWN) continue;
            for (int d = 0; d < 4; d++) {
                if (edge(s, cell, d) == UNKNOWN && !set(s, cell, d, forced)) return false;
            }
        }
        return true;
    }

    private State initial(boolean trackLoops) {
        int n = h * w;
        State s = new State();
        s.edges = new byte[n * 2];
        if (trackLoops) {
            s.otherEnd = new int[n];
            s.pathLen = new int[n];
            for (int i = 0; i < n; i++) {
                s.otherEnd[i] = i;
                s.pathLen[i] = 1;
            }
        }
        for (int cell = 0; cell < n; cell++) {
            s.push(cell);
            int shape = SHAPES.indexOf(grid[cell]);
            for (int d = 0; d < 4; d++) {
                int nb = neighbor(cell, d);
                if (nb < 0) continue;
                boolean blocked = grid[cell] == '#' || grid[nb] == '#';
                if (blocked && !set(s, cell, d, NO)) return null;
                if (shape >= 0 && !set(s, cell, d, (MASKS[shape] >> d & 1) == 1 ? YES : NO)) return null;
            }
        }
        return s;
    }

    /** Depth-first search over undecided edges, preferring to extend open path ends. */
    private State solve(State s) {
        if (!propagate(s)) return null;
        int cell = -1, dir = -1;
        for (int pass = 1; pass >= 0 && cell < 0; pass--) {
            for (int c = 0; c < h * w && cell < 0; c++) {
                if (grid[c] == '#' || (pass == 1 && count(s, c, YES) != 1)) continue;
                for (int d = 0; d < 4; d++) {
                    if (edge(s, c, d) == UNKNOWN) {
                        cell = c;
                        dir = d;
                        break;
                    }
                }
            }
        }
        if (cell < 0) return s;
        State attempt = s.copy();
        if (set(attempt, cell, dir, YES)) {
            State found = solve(attempt);
            if (found != null) return found;
        }
        attempt = s.copy();
        return set(attempt, cell, dir, NO) ? solve(attempt) : null;
    }

    private long printTime(State s) {
        long total = 0;
        for (int cell = 0; cell < h * w; cell++) {
            if (grid[cell] == '#' || count(s, cell, YES) != 2) continue;
            int mask = 0;
            for (int d = 0; d < 4; d++) if (edge(s, cell, d) == YES) mask |= 1 << d;
            int shape = Arrays.binarySearch(MASKS_SORTED, mask);
            total += (long) COST[SHAPE_OF_SORTED[shape]] * (1 + cell / w + 1000L * (cell % w));
        }
        return total;
    }

    private static final int[] SHAPE_OF_SORTED;
    private static final int[] MASKS_SORTED;

    static {
        Integer[] order = {0, 1, 2, 3, 4, 5};
        Arrays.sort(order, (a, b) -> Integer.compare(MASKS[a], MASKS[b]));
        SHAPE_OF_SORTED = new int[6];
        MASKS_SORTED = new int[6];
        for (int i = 0; i < 6; i++) {
            SHAPE_OF_SORTED[i] = order[i];
            MASKS_SORTED[i] = MASKS[order[i]];
        }
    }

    public static void main(String[] args) throws IOException {
        List<String> lines = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"))
            .stream().map(String::strip).filter(l -> !l.isEmpty()).toList();
        Solution board = new Solution(lines);

        State deduced = board.initial(false);
        board.propagate(deduced);
        System.out.println("Part 1: " + board.printTime(deduced));

        State repaired = board.solve(board.initial(true));
        System.out.println("Part 2: " + board.printTime(repaired));
    }
}
