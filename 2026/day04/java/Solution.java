import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

public class Solution {
    private static final byte WILDCARD = '?';

    public static void main(String[] args) throws IOException {
        List<String> lines = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"));

        long part1 = 0;
        StringBuilder joined = new StringBuilder();
        for (String line : lines) {
            String barcode = line.strip();
            if (barcode.isEmpty()) {
                continue;
            }
            part1 += shortestPeriod(barcode.getBytes());
            joined.append(barcode);
        }
        int part2 = shortestPeriod(joined.toString().getBytes());

        System.out.println("Part 1: " + part1);
        System.out.println("Part 2: " + part2);
    }

    /** Smallest period p such that every position's known colors agree with its residue class mod p. */
    private static int shortestPeriod(byte[] barcode) {
        int n = barcode.length;
        byte[] slots = new byte[Math.max(n, 1)];
        for (int period = 1; period < n; period++) {
            if (fits(barcode, period, slots)) {
                return period;
            }
        }
        return Math.max(n, 1);
    }

    private static boolean fits(byte[] barcode, int period, byte[] slots) {
        java.util.Arrays.fill(slots, 0, period, (byte) 0);
        for (int i = 0, slot = 0; i < barcode.length; i++) {
            byte color = barcode[i];
            if (color != WILDCARD) {
                if (slots[slot] == 0) {
                    slots[slot] = color;
                } else if (slots[slot] != color) {
                    return false;
                }
            }
            if (++slot == period) {
                slot = 0;
            }
        }
        return true;
    }
}
