import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.stream.IntStream;

public class Solution {
    public static void main(String[] args) throws IOException {
        Path input = Path.of(args.length > 0 ? args[0] : "../input.txt");

        int[] ids = Files.readAllLines(input).stream()
                .map(String::strip)
                .filter(line -> !line.isEmpty())
                .mapToInt(Integer::parseInt)
                .toArray();

        int[] counts = new int[IntStream.of(ids).max().orElse(0) + 1];
        for (int id : ids) {
            counts[id]++;
        }

        long mostCommon = product(counts, Comparator.<Integer>comparingInt(id -> counts[id]).reversed());
        long leastCommon = product(counts, Comparator.comparingInt(id -> counts[id]));

        System.out.println("Part 1: " + mostCommon);
        System.out.println("Part 2: " + leastCommon);
    }

    private static long product(int[] counts, Comparator<Integer> order) {
        return IntStream.range(0, counts.length)
                .filter(id -> counts[id] > 0)
                .boxed()
                .sorted(order)
                .limit(3)
                .mapToLong(Integer::longValue)
                .reduce(1L, (a, b) -> a * b);
    }
}
