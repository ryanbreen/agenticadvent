import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.PriorityQueue;

/**
 * Day 12: Unfathomable Workshop.
 *
 * Every mundane room has one door per side, centred, so a whole expanded block
 * can be summarised by the shortest distances between the four central doors on
 * its sides. A block one level up is a grid of child blocks joined door to door;
 * Dijkstra over that small grid yields the parent's 4x4 matrix. Eight expansions
 * means nine compositions, never the 6e12-wide map itself.
 */
public class Solution {
    private static final int N = 0, S = 1, W = 2, E = 3;
    private static final long INF = Long.MAX_VALUE / 4;
    private static final char ROOT = 'T';
    private static final int EXPANSIONS = 8;

    record Room(char name, String[] names, String[] floor) {}

    static Map<Character, Room> parse(String text) {
        List<String> lines = text.lines().filter(l -> !l.isBlank()).toList();
        int size = lines.get(1).length();
        int block = 1 + 2 * size;
        Map<Character, Room> rooms = new HashMap<>();
        for (int at = 0; at < lines.size(); at += block) {
            char name = lines.get(at).charAt(6);
            String[] names = lines.subList(at + 1, at + 1 + size).toArray(String[]::new);
            String[] floor = lines.subList(at + 1 + size, at + block).toArray(String[]::new);
            rooms.put(name, new Room(name, names, floor));
        }
        return rooms;
    }

    /** Distances between the four doors of a mundane room, by breadth-first search. */
    static long[][] mundane(String[] floor) {
        int n = floor.length, c = n / 2;
        int[][] doors = {{0, c}, {n - 1, c}, {c, 0}, {c, n - 1}};
        long[][] matrix = new long[4][4];
        for (int a = 0; a < 4; a++) {
            int[][] dist = new int[n][n];
            for (int[] row : dist) Arrays.fill(row, -1);
            var queue = new ArrayDeque<int[]>();
            dist[doors[a][0]][doors[a][1]] = 0;
            queue.add(doors[a]);
            while (!queue.isEmpty()) {
                int[] p = queue.poll();
                for (int[] d : new int[][] {{1, 0}, {-1, 0}, {0, 1}, {0, -1}}) {
                    int r = p[0] + d[0], q = p[1] + d[1];
                    if (r >= 0 && q >= 0 && r < n && q < n && floor[r].charAt(q) == '.' && dist[r][q] < 0) {
                        dist[r][q] = dist[p[0]][p[1]] + 1;
                        queue.add(new int[] {r, q});
                    }
                }
            }
            for (int b = 0; b < 4; b++) {
                int d = dist[doors[b][0]][doors[b][1]];
                matrix[a][b] = d < 0 ? INF : d;
            }
        }
        return matrix;
    }

    /** Door-to-door distances of a block whose child grid is {@code names}, given the children's matrices. */
    static long[][] compose(String[] names, Map<Character, long[][]> children) {
        int n = names.length, c = n / 2;
        int[] ports = {c * 4 + N, ((n - 1) * n + c) * 4 + S, c * n * 4 + W, (c * n + n - 1) * 4 + E};
        long[][] matrix = new long[4][4];
        for (int a = 0; a < 4; a++) {
            long[] dist = new long[n * n * 4];
            Arrays.fill(dist, INF);
            dist[ports[a]] = 0;
            var queue = new PriorityQueue<long[]>((x, y) -> Long.compare(x[0], y[0]));
            queue.add(new long[] {0, ports[a]});
            while (!queue.isEmpty()) {
                long[] top = queue.poll();
                int u = (int) top[1];
                if (top[0] > dist[u]) continue;
                int cell = u / 4, side = u % 4, i = cell / n, j = cell % n;
                long[] row = children.get(names[i].charAt(j))[side];
                for (int b = 0; b < 4; b++) {
                    if (row[b] < INF) relax(dist, queue, cell * 4 + b, top[0] + row[b]);
                }
                switch (side) {
                    case N -> { if (i > 0) relax(dist, queue, (cell - n) * 4 + S, top[0] + 1); }
                    case S -> { if (i < n - 1) relax(dist, queue, (cell + n) * 4 + N, top[0] + 1); }
                    case W -> { if (j > 0) relax(dist, queue, (cell - 1) * 4 + E, top[0] + 1); }
                    default -> { if (j < n - 1) relax(dist, queue, (cell + 1) * 4 + W, top[0] + 1); }
                }
            }
            for (int b = 0; b < 4; b++) matrix[a][b] = dist[ports[b]];
        }
        return matrix;
    }

    private static void relax(long[] dist, PriorityQueue<long[]> queue, int v, long d) {
        if (d < dist[v]) {
            dist[v] = d;
            queue.add(new long[] {d, v});
        }
    }

    static long part1(Map<Character, Room> rooms) {
        Map<Character, long[][]> level = new HashMap<>();
        rooms.forEach((name, room) -> level.put(name, mundane(room.floor())));
        for (int i = 0; i <= EXPANSIONS; i++) {
            Map<Character, long[][]> next = new HashMap<>();
            rooms.forEach((name, room) -> next.put(name, compose(room.names(), level)));
            level.putAll(next);
        }
        return level.get(ROOT)[W][E];
    }

    static long part2() {
        return 0;
    }

    public static void main(String[] args) throws IOException {
        var rooms = parse(Files.readString(Path.of(args.length > 0 ? args[0] : "../input.txt")));
        System.out.println("Part 1: " + part1(rooms));
        System.out.println("Part 2: " + part2());
    }
}
