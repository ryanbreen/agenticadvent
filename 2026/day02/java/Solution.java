import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

public class Solution {
    private static final String COLORS = "roygbv";
    private static final int N = COLORS.length();

    public static void main(String[] args) throws IOException {
        byte[] data = Files.readAllBytes(Path.of(args.length > 0 ? args[0] : "../input.txt"));

        int[] counts = new int[N];
        int[] program = new int[data.length];
        int length = 0;
        for (byte b : data) {
            int color = COLORS.indexOf(b);
            if (color >= 0) {
                program[length++] = color;
                counts[color]++;
            }
        }

        long part1 = 0;
        int position = 0;
        for (int i = 0; i < length; i++) {
            part1 += distance(position, program[i]);
            position = program[i];
        }

        long part2 = 0;
        position = 0;
        for (int step = 0; step < length; step++) {
            int best = -1;
            int bestDistance = 0;
            for (int color = 0; color < N; color++) {
                if (counts[color] == 0) continue;
                int d = distance(position, color);
                if (d > bestDistance) {
                    bestDistance = d;
                    best = color;
                }
            }
            counts[best]--;
            part2 += bestDistance;
            position = best;
        }

        System.out.println("Part 1: " + part1);
        System.out.println("Part 2: " + part2);
    }

    private static int distance(int from, int to) {
        int d = Math.floorMod(to - from, N);
        return d == 0 ? N : d;
    }
}
