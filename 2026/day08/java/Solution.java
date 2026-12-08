import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

public class Solution {
    private static final long PART2_OFFSET = 100_000_000_000_000L;

    /** Length of the string after the given number of steps. */
    private static long lengthAfter(long seedLength, long steps) {
        return seedLength + steps * (steps + 1) / 2;
    }

    /** Returns the letter at the 1-based position, without building the string. */
    private static char letterAt(String seed, long position) {
        final int seedLength = seed.length();
        while (position > seedLength) {
            // Smallest step k whose result is long enough to contain the position.
            long step = (long) Math.sqrt(2.0 * (position - seedLength));
            while (lengthAfter(seedLength, step) < position) step++;
            while (step > 0 && lengthAfter(seedLength, step - 1) >= position) step--;

            // Step k copies letters k..2k-1 reversed, so offset j came from 2k-j.
            long offset = position - lengthAfter(seedLength, step - 1);
            position = 2 * step - offset;
        }
        return seed.charAt((int) position - 1);
    }

    private static String password(String seed, long start, int length) {
        StringBuilder sb = new StringBuilder(length);
        for (int i = 0; i < length; i++) {
            sb.append(letterAt(seed, start + i));
        }
        return sb.toString();
    }

    private static String value(List<String> lines, int index) {
        String line = lines.get(index);
        return line.substring(line.indexOf(':') + 1).trim();
    }

    public static void main(String[] args) throws IOException {
        List<String> lines = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"));
        String seed = value(lines, 0);
        long start = Long.parseLong(value(lines, 1));
        int length = Integer.parseInt(value(lines, 2));

        System.out.println("Part 1: " + password(seed, start, length));
        System.out.println("Part 2: " + password(seed, start + PART2_OFFSET, length));
    }
}
