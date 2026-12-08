import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.function.LongUnaryOperator;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class Solution {
    private static final long SCREEN_LIMIT = 9999;
    private static final Pattern BUTTON = Pattern.compile("\\[([^\\]]+)]");

    public static void main(String[] args) throws IOException {
        String input = Files.readString(Path.of(args.length > 0 ? args[0] : "../input.txt"));
        List<LongUnaryOperator> buttons = parseButtons(input);

        System.out.println("Part 1: " + sumWithinPresses(buttons, 3));
        System.out.println("Part 2: " + sumReachable(buttons));
    }

    private static List<LongUnaryOperator> parseButtons(String input) {
        List<LongUnaryOperator> buttons = new ArrayList<>();
        Matcher m = BUTTON.matcher(input);
        while (m.find()) {
            String label = m.group(1);
            switch (label) {
                case "oct" -> buttons.add(v -> Long.parseLong(Long.toOctalString(v)));
                case "bksp" -> buttons.add(v -> v / 10);
                default -> {
                    if (label.contains("->")) {
                        String[] parts = label.split("->");
                        buttons.add(v -> Long.parseLong(Long.toString(v).replace(parts[0], parts[1])));
                    } else if (label.charAt(0) == '*') {
                        long a = Long.parseLong(label.substring(1));
                        buttons.add(v -> v * a);
                    } else if (label.charAt(0) == '/') {
                        long a = Long.parseLong(label.substring(1));
                        buttons.add(v -> v / a);
                    } else {
                        buttons.add(v -> v == 0 ? Long.parseLong(label) : Long.parseLong(v + label));
                    }
                }
            }
        }
        return buttons;
    }

    private static long sumWithinPresses(List<LongUnaryOperator> buttons, int presses) {
        Set<Long> seen = new HashSet<>();
        seen.add(0L);
        Set<Long> frontier = Set.of(0L);
        for (int step = 0; step < presses; step++) {
            Set<Long> next = new HashSet<>();
            for (long v : frontier) {
                for (LongUnaryOperator b : buttons) {
                    long r = b.applyAsLong(v);
                    if (seen.add(r)) next.add(r);
                }
            }
            frontier = next;
        }
        return seen.stream().mapToLong(Long::longValue).sum();
    }

    private static long sumReachable(List<LongUnaryOperator> buttons) {
        boolean[] seen = new boolean[(int) SCREEN_LIMIT + 1];
        int[] stack = new int[seen.length];
        int top = 0;
        stack[top++] = 0;
        seen[0] = true;
        long sum = 0;
        while (top > 0) {
            int v = stack[--top];
            sum += v;
            for (LongUnaryOperator b : buttons) {
                long r = b.applyAsLong(v);
                if (r > SCREEN_LIMIT) r = v;
                if (!seen[(int) r]) {
                    seen[(int) r] = true;
                    stack[top++] = (int) r;
                }
            }
        }
        return sum;
    }
}
