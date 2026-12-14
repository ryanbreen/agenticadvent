import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public class Solution {
    private static final long LO = Long.MIN_VALUE / 4;
    private static final long HI = Long.MAX_VALUE / 4;
    private static final int NONE = 0, LESS = 1, GREATER = 2;

    /** One instruction: acc = acc + x, or acc = x - acc, optionally guarded by acc < y / acc > y. */
    private record Instruction(boolean subtract, long x, int cond, long y) {
        boolean applies(long acc) {
            return switch (cond) {
                case LESS -> acc < y;
                case GREATER -> acc > y;
                default -> true;
            };
        }

        long apply(long acc) {
            if (!applies(acc)) return acc;
            return subtract ? x - acc : acc + x;
        }

        /** Inclusive range of accumulator values for which the instruction runs. */
        long[] condRange() {
            return switch (cond) {
                case LESS -> new long[] {LO, y - 1};
                case GREATER -> new long[] {y + 1, HI};
                default -> new long[] {LO, HI};
            };
        }
    }

    private static Instruction parse(String line) {
        String[] t = line.trim().split("\\s+");
        boolean subtract = !t[2].equals("acc");
        long x = Long.parseLong(subtract ? t[2] : t[4]);
        int cond = NONE;
        long y = 0;
        if (t.length > 6) {
            cond = t[t.length - 2].equals("<") ? LESS : GREATER;
            y = Long.parseLong(t[t.length - 1]);
        }
        return new Instruction(subtract, x, cond, y);
    }

    private static void addClipped(List<long[]> out, long a, long b, long[] clip) {
        long lo = Math.max(a, clip[0]);
        long hi = Math.min(b, clip[1]);
        if (lo <= hi) out.add(new long[] {lo, hi});
    }

    /** Set of accumulator values before the instruction that lead to a value in {@code after}. */
    private static List<long[]> preimage(Instruction in, List<long[]> after) {
        long[] ran = in.condRange();
        long[] skipped = switch (in.cond) {
            case LESS -> new long[] {in.y, HI};
            case GREATER -> new long[] {LO, in.y};
            default -> new long[] {1, 0};
        };
        List<long[]> before = new ArrayList<>();
        for (long[] r : after) {
            if (in.subtract) addClipped(before, in.x - r[1], in.x - r[0], ran);
            else addClipped(before, r[0] - in.x, r[1] - in.x, ran);
            addClipped(before, r[0], r[1], skipped);
        }
        before.sort((p, q) -> Long.compare(p[0], q[0]));
        List<long[]> merged = new ArrayList<>();
        for (long[] r : before) {
            long[] last = merged.isEmpty() ? null : merged.get(merged.size() - 1);
            if (last != null && r[0] <= last[1] + 1) last[1] = Math.max(last[1], r[1]);
            else merged.add(r);
        }
        return merged;
    }

    public static void main(String[] args) throws IOException {
        List<Instruction> program = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"))
                .stream().filter(l -> !l.isBlank()).map(Solution::parse).toList();

        long acc = 2026;
        for (Instruction in : program) acc = in.apply(acc);

        List<long[]> set = List.of(new long[] {2026, 2026});
        for (int i = program.size() - 1; i >= 0; i--) set = preimage(program.get(i), set);
        long count = 0;
        for (long[] r : set) count += r[1] - r[0] + 1;

        System.out.println("Part 1: " + acc);
        System.out.println("Part 2: " + count);
    }
}
