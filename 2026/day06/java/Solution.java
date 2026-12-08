import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

public class Solution {
    private static final int[][] ANCHORS = {{1, 47, 30}, {2, 29, 59}, {3, 56, 35}};
    private static final int TARGET = 2026;

    public static void main(String[] args) throws IOException {
        List<String> lines = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"));
        int[][] graph = parse(lines);
        int lights = (int) Arrays.stream(graph).filter(n -> n.length > 0).count();
        int side = (int) Math.round(Math.sqrt(lights));

        int corner = findCorner(graph);
        int[] fromCorner = bfs(graph, corner);
        int sideCorner = cornerAtDistance(graph, fromCorner, side - 1);
        int[] fromSide = bfs(graph, sideCorner);

        int[] gx = new int[graph.length];
        int[] gy = new int[graph.length];
        int span = side - 1;
        for (int id = 1; id < graph.length; id++) {
            if (graph[id].length == 0) continue;
            gx[id] = (fromCorner[id] - fromSide[id] + span) / 2;
            gy[id] = (fromCorner[id] + fromSide[id] - span) / 2;
        }

        int mid = span / 2;
        int center = 0;
        for (int id = 1; id < graph.length; id++) {
            if (graph[id].length == 0) continue;
            if (gx[id] == mid && gy[id] == mid) {
                center = id;
                break;
            }
        }
        System.out.println("Part 1: " + center);
        System.out.println("Part 2: " + orient(gx, gy));
    }

    private static int[][] parse(List<String> lines) {
        int max = 0;
        List<int[]> edges = new ArrayList<>();
        for (String line : lines) {
            if (line.isBlank()) continue;
            String[] halves = line.trim().split("-");
            int from = Integer.parseInt(halves[0]);
            max = Math.max(max, from);
            for (String part : halves[1].split(",")) {
                int to = Integer.parseInt(part);
                max = Math.max(max, to);
                edges.add(new int[] {from, to});
            }
        }
        int[] degree = new int[max + 1];
        for (int[] e : edges) {
            degree[e[0]]++;
            degree[e[1]]++;
        }
        int[][] graph = new int[max + 1][];
        for (int i = 0; i <= max; i++) graph[i] = new int[degree[i]];
        int[] fill = new int[max + 1];
        for (int[] e : edges) {
            graph[e[0]][fill[e[0]]++] = e[1];
            graph[e[1]][fill[e[1]]++] = e[0];
        }
        return graph;
    }

    private static int findCorner(int[][] graph) {
        for (int id = 1; id < graph.length; id++) {
            if (graph[id].length == 2) return id;
        }
        throw new IllegalStateException("no corner");
    }

    private static int cornerAtDistance(int[][] graph, int[] dist, int wanted) {
        for (int id = 1; id < graph.length; id++) {
            if (graph[id].length == 2 && dist[id] == wanted) return id;
        }
        throw new IllegalStateException("no adjacent corner");
    }

    private static int[] bfs(int[][] graph, int start) {
        int[] dist = new int[graph.length];
        Arrays.fill(dist, -1);
        int[] queue = new int[graph.length];
        int head = 0;
        int tail = 0;
        queue[tail++] = start;
        dist[start] = 0;
        while (head < tail) {
            int node = queue[head++];
            for (int next : graph[node]) {
                if (dist[next] < 0) {
                    dist[next] = dist[node] + 1;
                    queue[tail++] = next;
                }
            }
        }
        return dist;
    }

    private static String orient(int[] gx, int[] gy) {
        int[] a = ANCHORS[0];
        int[] b = ANCHORS[1];
        int[] c = ANCHORS[2];
        long ux = gx[b[0]] - gx[a[0]];
        long uy = gy[b[0]] - gy[a[0]];
        long vx = gx[c[0]] - gx[a[0]];
        long vy = gy[c[0]] - gy[a[0]];
        long wx = gx[TARGET] - gx[a[0]];
        long wy = gy[TARGET] - gy[a[0]];
        long det = ux * vy - uy * vx;
        long p = wx * vy - wy * vx;
        long q = ux * wy - uy * wx;
        long x = a[1] + Math.round((double) (p * (b[1] - a[1]) + q * (c[1] - a[1])) / det);
        long y = a[2] + Math.round((double) (p * (b[2] - a[2]) + q * (c[2] - a[2])) / det);
        return x + "," + y;
    }
}
