import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public class Solution {
    public static void main(String[] args) throws IOException {
        List<String> lines = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"));
        lines.removeIf(String::isBlank);
        int rows = lines.size();
        int cols = lines.get(0).length();

        boolean[][] tree = new boolean[rows][cols];
        List<int[]> trees = new ArrayList<>();
        for (int y = 0; y < rows; y++) {
            for (int x = 0; x < cols; x++) {
                if (lines.get(y).charAt(x) == '#') {
                    tree[y][x] = true;
                    trees.add(new int[] {x, y});
                }
            }
        }

        // Every square is seen once per edge when edges are walked in one rotational direction.
        long axisAligned = 0;
        long any = 0;
        for (int[] a : trees) {
            for (int[] b : trees) {
                int dx = b[0] - a[0];
                int dy = b[1] - a[1];
                if (dx == 0 && dy == 0) continue;
                // Rotate the edge a->b by 90 degrees to find the other two corners.
                int cx = b[0] - dy, cy = b[1] + dx;
                int ex = a[0] - dy, ey = a[1] + dx;
                if (isTree(tree, cx, cy) && isTree(tree, ex, ey)) {
                    any++;
                    if (dx == 0 || dy == 0) axisAligned++;
                }
            }
        }

        System.out.println("Part 1: " + axisAligned / 4);
        System.out.println("Part 2: " + any / 4);
    }

    private static boolean isTree(boolean[][] tree, int x, int y) {
        return y >= 0 && y < tree.length && x >= 0 && x < tree[0].length && tree[y][x];
    }
}
