import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class Solution {
    record Point(long x, long y) {}

    /**
     * One instruction as a linear equation: sum(coefficient * location) = target.
     * "A is at p" is A = p, "A is d from B" is A - B = d, "A is between B and C" is 2A - B - C = 0.
     */
    record Equation(String[] names, int[] coefficients, Point target) {}

    private static final double EPSILON = 1e-9;
    private static final Pattern AT = Pattern.compile("(\\w+) is at (-?\\d+),(-?\\d+)");
    private static final Pattern OFFSET = Pattern.compile("(\\w+) is ([+-]\\d+),([+-]\\d+) from (\\w+)");
    private static final Pattern BETWEEN = Pattern.compile("(\\w+) is between (\\w+) and (\\w+)");

    public static void main(String[] args) throws IOException {
        List<String> lines = Files.readAllLines(Path.of(args.length > 0 ? args[0] : "../input.txt"));
        Map<String, Point> known = solve(parse(lines));
        System.out.println("Part 1: " + format(known.get("SHOVEL")));
        System.out.println("Part 2: " + format(known.get("X")));
    }

    private static List<Equation> parse(List<String> lines) {
        List<Equation> equations = new ArrayList<>();
        for (String line : lines) {
            Matcher m;
            if ((m = AT.matcher(line)).matches()) {
                equations.add(new Equation(new String[] {m.group(1)}, new int[] {1}, point(m.group(2), m.group(3))));
            } else if ((m = OFFSET.matcher(line)).matches()) {
                equations.add(new Equation(new String[] {m.group(1), m.group(4)}, new int[] {1, -1},
                        point(m.group(2), m.group(3))));
            } else if ((m = BETWEEN.matcher(line)).matches()) {
                equations.add(new Equation(new String[] {m.group(1), m.group(2), m.group(3)}, new int[] {2, -1, -1},
                        new Point(0, 0)));
            }
        }
        return equations;
    }

    private static Point point(String x, String y) {
        return new Point(Long.parseLong(x), Long.parseLong(y));
    }

    /** Repeatedly solves any equation that has exactly one unknown location left, in either direction. */
    private static Map<String, Point> solve(List<Equation> equations) {
        Map<String, Point> known = new HashMap<>();
        List<Equation> pending = new ArrayList<>(equations);
        boolean progress = true;
        while (progress) {
            progress = false;
            for (var it = pending.iterator(); it.hasNext();) {
                Equation eq = it.next();
                int unknown = -1;
                int unknownCount = 0;
                long x = eq.target().x();
                long y = eq.target().y();
                for (int i = 0; i < eq.names().length; i++) {
                    Point p = known.get(eq.names()[i]);
                    if (p == null) {
                        unknown = i;
                        unknownCount++;
                    } else {
                        x -= eq.coefficients()[i] * p.x();
                        y -= eq.coefficients()[i] * p.y();
                    }
                }
                if (unknownCount > 1) {
                    continue;
                }
                if (unknownCount == 1) {
                    int c = eq.coefficients()[unknown];
                    known.put(eq.names()[unknown], new Point(x / c, y / c));
                    progress = true;
                }
                it.remove();
            }
        }
        eliminate(pending, known);
        return known;
    }

    /**
     * Gauss-Jordan elimination over what propagation could not settle (mutually dependent locations).
     * A location is determined when its reduced row mentions no other location.
     */
    private static void eliminate(List<Equation> pending, Map<String, Point> known) {
        Map<String, Integer> index = new HashMap<>();
        for (Equation eq : pending) {
            for (String name : eq.names()) {
                if (!known.containsKey(name)) {
                    index.putIfAbsent(name, index.size());
                }
            }
        }
        int n = index.size();
        double[][] rows = new double[pending.size()][n + 2];
        for (int r = 0; r < rows.length; r++) {
            Equation eq = pending.get(r);
            rows[r][n] = eq.target().x();
            rows[r][n + 1] = eq.target().y();
            for (int i = 0; i < eq.names().length; i++) {
                Point p = known.get(eq.names()[i]);
                if (p == null) {
                    rows[r][index.get(eq.names()[i])] += eq.coefficients()[i];
                } else {
                    rows[r][n] -= eq.coefficients()[i] * p.x();
                    rows[r][n + 1] -= eq.coefficients()[i] * p.y();
                }
            }
        }

        int[] pivotRow = new int[n];
        int next = 0;
        for (int col = 0; col < n && next < rows.length; col++) {
            int best = next;
            for (int r = next + 1; r < rows.length; r++) {
                if (Math.abs(rows[r][col]) > Math.abs(rows[best][col])) {
                    best = r;
                }
            }
            pivotRow[col] = -1;
            if (Math.abs(rows[best][col]) < EPSILON) {
                continue;
            }
            double[] pivot = rows[best];
            rows[best] = rows[next];
            rows[next] = pivot;
            double scale = pivot[col];
            for (int k = col; k < n + 2; k++) {
                pivot[k] /= scale;
            }
            for (int r = 0; r < rows.length; r++) {
                double factor = rows[r][col];
                if (r != next && Math.abs(factor) > EPSILON) {
                    for (int k = col; k < n + 2; k++) {
                        rows[r][k] -= factor * pivot[k];
                    }
                }
            }
            pivotRow[col] = next++;
        }

        for (Map.Entry<String, Integer> entry : index.entrySet()) {
            int col = entry.getValue();
            if (pivotRow[col] < 0) {
                continue;
            }
            double[] row = rows[pivotRow[col]];
            boolean determined = true;
            for (int k = 0; k < n && determined; k++) {
                determined = k == col || Math.abs(row[k]) < EPSILON;
            }
            if (determined) {
                known.put(entry.getKey(), new Point(Math.round(row[n]), Math.round(row[n + 1])));
            }
        }
    }

    private static String format(Point p) {
        return p.x() + "," + p.y();
    }
}
