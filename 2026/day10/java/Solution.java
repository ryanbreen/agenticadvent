import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

public class Solution {
    private static final int[] DR = {-1, 1, 0, 0};
    private static final int[] DC = {0, 0, -1, 1};
    private static final int UNREACHABLE = Integer.MAX_VALUE / 4;
    private static final int BITS_PER_ROBOT = 16;
    private static final int MAX_ROBOTS_PER_GROUP = Long.SIZE / BITS_PER_ROBOT;

    /** A walled-in map. next[dir][cell] is the cell reached by moving, or -1 if blocked. */
    private record Region(int width, int[][] next, boolean[] shelter, int[] robots) {
        static Region parse(String block) {
            String[] rows = block.split("\n");
            int height = rows.length;
            int width = rows[0].length();
            boolean[] shelter = new boolean[width * height];
            
            int[][] next = new int[4][width * height];
            for (int[] row : next) {
                Arrays.fill(row, -1);
            }
            List<Integer> robotCells = new ArrayList<>();
            for (int y = 0; y < height; y++) {
                for (int x = 0; x < width; x++) {
                    char c = rows[y].charAt(x);
                    if (c == '#') {
                        continue;
                    }
                    int cell = y * width + x;
                    shelter[cell] = c == 'S';
                    if (c == '@') {
                        robotCells.add(cell);
                    }
                    for (int d = 0; d < 4; d++) {
                        int ny = y + DR[d];
                        int nx = x + DC[d];
                        if (ny >= 0 && ny < height && nx >= 0 && nx < width && rows[ny].charAt(nx) != '#') {
                            next[d][cell] = ny * width + nx;
                        }
                    }
                }
            }
            int[] robots = robotCells.stream().mapToInt(Integer::intValue).toArray();
            return new Region(width, next, shelter, robots);
        }

        int cells() {
            return shelter.length;
        }
    }

    // ---- Part 1: every robot walks on its own ----

    private static int[] distancesFrom(Region region, int start) {
        int[] dist = new int[region.cells()];
        Arrays.fill(dist, UNREACHABLE);
        int[] queue = new int[region.cells()];
        int head = 0;
        int tail = 0;
        dist[start] = 0;
        queue[tail++] = start;
        while (head < tail) {
            int cell = queue[head++];
            for (int[] step : region.next()) {
                int target = step[cell];
                if (target >= 0 && dist[target] == UNREACHABLE) {
                    dist[target] = dist[cell] + 1;
                    queue[tail++] = target;
                }
            }
        }
        return dist;
    }

    /** Cheapest way to give each robot its own shelter, as an assignment over shelter subsets. */
    private static int minTotalMoves(Region region) {
        int[] shelters = new int[region.cells()];
        int shelterCount = 0;
        for (int cell = 0; cell < region.cells(); cell++) {
            if (region.shelter()[cell]) {
                shelters[shelterCount++] = cell;
            }
        }
        int robotCount = region.robots().length;
        int[][] cost = new int[robotCount][shelterCount];
        for (int i = 0; i < robotCount; i++) {
            int[] dist = distancesFrom(region, region.robots()[i]);
            for (int j = 0; j < shelterCount; j++) {
                cost[i][j] = dist[shelters[j]];
            }
        }
        int[] best = new int[1 << shelterCount];
        Arrays.fill(best, UNREACHABLE);
        best[0] = 0;
        int answer = UNREACHABLE;
        for (int mask = 0; mask < best.length; mask++) {
            int robot = Integer.bitCount(mask);
            if (best[mask] >= UNREACHABLE) {
                continue;
            }
            if (robot == robotCount) {
                answer = Math.min(answer, best[mask]);
                continue;
            }
            for (int j = 0; j < shelterCount; j++) {
                if ((mask & (1 << j)) == 0 && cost[robot][j] < UNREACHABLE) {
                    int with = mask | (1 << j);
                    best[with] = Math.min(best[with], best[mask] + cost[robot][j]);
                }
            }
        }
        return answer;
    }

    // ---- Part 2: one instruction moves every robot ----

    /**
     * The reachable joint states of robots that share a connected area, with the broadcast
     * transitions between them and each state's distance to "everyone sheltered".
     */
    private record Group(int[][] next, int[] toGoal) {
        int size() {
            return toGoal.length;
        }
    }

    private static Group buildGroup(Region region, int[] robots) {
        if (robots.length > MAX_ROBOTS_PER_GROUP) {
            throw new IllegalArgumentException("too many robots in one area: " + robots.length);
        }
        Map<Long, Integer> index = new HashMap<>();
        List<Long> states = new ArrayList<>();
        long start = pack(robots);
        index.put(start, 0);
        states.add(start);
        List<int[]> moves = new ArrayList<>();
        for (int i = 0; i < states.size(); i++) {
            int[] row = new int[4];
            for (int d = 0; d < 4; d++) {
                long target = step(region, states.get(i), robots.length, d);
                Integer id = index.get(target);
                if (id == null) {
                    id = states.size();
                    index.put(target, id);
                    states.add(target);
                }
                row[d] = id;
            }
            moves.add(row);
        }

        int n = states.size();
        int[][] next = new int[4][n];
        int[] indegree = new int[n + 1];
        for (int s = 0; s < n; s++) {
            for (int d = 0; d < 4; d++) {
                next[d][s] = moves.get(s)[d];
                indegree[next[d][s] + 1]++;
            }
        }
        for (int s = 0; s < n; s++) {
            indegree[s + 1] += indegree[s];
        }
        int[] predecessors = new int[4 * n];
        int[] fill = Arrays.copyOf(indegree, n);
        for (int s = 0; s < n; s++) {
            for (int d = 0; d < 4; d++) {
                predecessors[fill[next[d][s]]++] = s;
            }
        }

        int[] toGoal = new int[n];
        Arrays.fill(toGoal, UNREACHABLE);
        ArrayDeque<Integer> queue = new ArrayDeque<>();
        for (int s = 0; s < n; s++) {
            if (allSheltered(region, unpack(states.get(s), robots.length))) {
                toGoal[s] = 0;
                queue.add(s);
            }
        }
        while (!queue.isEmpty()) {
            int s = queue.poll();
            for (int k = indegree[s]; k < indegree[s + 1]; k++) {
                int p = predecessors[k];
                if (toGoal[p] == UNREACHABLE) {
                    toGoal[p] = toGoal[s] + 1;
                    queue.add(p);
                }
            }
        }
        return new Group(next, toGoal);
    }

    private static boolean allSheltered(Region region, int[] positions) {
        for (int p : positions) {
            if (!region.shelter()[p]) {
                return false;
            }
        }
        return true;
    }

    private static long pack(int[] positions) {
        int[] sorted = positions.clone();
        Arrays.sort(sorted);
        long packed = 0;
        for (int p : sorted) {
            packed = (packed << BITS_PER_ROBOT) | p;
        }
        return packed;
    }

    private static int[] unpack(long packed, int count) {
        int[] positions = new int[count];
        for (int i = count - 1; i >= 0; i--) {
            positions[i] = (int) (packed & ((1 << BITS_PER_ROBOT) - 1));
            packed >>>= BITS_PER_ROBOT;
        }
        return positions;
    }

    /** Applies one broadcast instruction; robots in front move first so followers can step into the gap. */
    private static long step(Region region, long packed, int count, int dir) {
        int[] positions = unpack(packed, count);
        int width = region.width();
        int[] key = new int[count];
        Integer[] order = new Integer[count];
        for (int i = 0; i < count; i++) {
            int row = positions[i] / width;
            int col = positions[i] % width;
            key[i] = switch (dir) {
                case 0 -> row;
                case 1 -> -row;
                case 2 -> col;
                default -> -col;
            };
            order[i] = i;
        }
        Arrays.sort(order, (a, b) -> Integer.compare(key[a], key[b]));
        for (int i : order) {
            int target = region.next()[dir][positions[i]];
            if (target >= 0 && !occupied(positions, target)) {
                positions[i] = target;
            }
        }
        return pack(positions);
    }

    private static boolean occupied(int[] positions, int cell) {
        for (int p : positions) {
            if (p == cell) {
                return true;
            }
        }
        return false;
    }

    private static int minBroadcastMoves(Region region) {
        Map<Integer, List<Integer>> byArea = new HashMap<>();
        int[] area = areas(region);
        for (int robot : region.robots()) {
            byArea.computeIfAbsent(area[robot], k -> new ArrayList<>()).add(robot);
        }
        List<Group> groups = new ArrayList<>();
        for (List<Integer> robots : byArea.values()) {
            groups.add(buildGroup(region, robots.stream().mapToInt(Integer::intValue).toArray()));
        }
        return searchGroups(groups);
    }

    /** Labels each open cell with the lowest cell index of its connected area. */
    private static int[] areas(Region region) {
        int[] area = new int[region.cells()];
        Arrays.fill(area, -1);
        int[] stack = new int[region.cells()];
        for (int origin = 0; origin < area.length; origin++) {
            if (area[origin] >= 0) {
                continue;
            }
            int top = 0;
            area[origin] = origin;
            stack[top++] = origin;
            while (top > 0) {
                int cell = stack[--top];
                for (int[] step : region.next()) {
                    int target = step[cell];
                    if (target >= 0 && area[target] < 0) {
                        area[target] = origin;
                        stack[top++] = target;
                    }
                }
            }
        }
        return area;
    }

    /**
     * A* over the product of the groups' state spaces. The heuristic (the slowest group's
     * remaining distance) is consistent, so the first goal popped is optimal and a state
     * only needs expanding once.
     */
    private static int searchGroups(List<Group> groups) {
        int n = groups.size();
        long[] radix = new long[n];
        long total = 1;
        for (int g = 0; g < n; g++) {
            radix[g] = total;
            total = Math.multiplyExact(total, (long) groups.get(g).size());
        }

        int[] current = new int[n];
        int[] moved = new int[n];
        long startHeuristic = heuristic(groups, new int[n]);
        if (startHeuristic >= UNREACHABLE) {
            throw new IllegalStateException("robots cannot all reach shelters");
        }
        List<LongList> buckets = new ArrayList<>();
        LongSet closed = new LongSet();
        push(buckets, (int) startHeuristic, 0);
        for (int f = (int) startHeuristic; f < buckets.size(); f++) {
            LongList bucket = buckets.get(f);
            if (bucket == null) {
                continue;
            }
            for (int i = 0; i < bucket.size(); i++) {
                long code = bucket.get(i);
                if (!closed.add(code)) {
                    continue;
                }
                decode(code, groups, radix, current);
                int h = heuristic(groups, current);
                if (h == 0) {
                    return f;
                }
                int g = f - h;
                for (int d = 0; d < 4; d++) {
                    long target = 0;
                    for (int k = 0; k < n; k++) {
                        moved[k] = groups.get(k).next()[d][current[k]];
                        target += moved[k] * radix[k];
                    }
                    int hMoved = heuristic(groups, moved);
                    if (target != code && hMoved < UNREACHABLE && !closed.contains(target)) {
                        push(buckets, g + 1 + hMoved, target);
                    }
                }
            }
            buckets.set(f, null);
        }
        throw new IllegalStateException("no broadcast sequence reaches the shelters");
    }

    private static void push(List<LongList> buckets, int f, long code) {
        while (buckets.size() <= f) {
            buckets.add(null);
        }
        LongList bucket = buckets.get(f);
        if (bucket == null) {
            bucket = new LongList();
            buckets.set(f, bucket);
        }
        bucket.add(code);
    }

    private static void decode(long code, List<Group> groups, long[] radix, int[] out) {
        for (int g = 0; g < out.length; g++) {
            out[g] = (int) (code / radix[g] % groups.get(g).size());
        }
    }

    private static int heuristic(List<Group> groups, int[] states) {
        int worst = 0;
        for (int g = 0; g < states.length; g++) {
            worst = Math.max(worst, groups.get(g).toGoal()[states[g]]);
        }
        return worst;
    }

    /** Growable list of primitive longs. */
    private static final class LongList {
        private long[] items = new long[16];
        private int size;

        void add(long value) {
            if (size == items.length) {
                items = Arrays.copyOf(items, size * 2);
            }
            items[size++] = value;
        }

        long get(int i) {
            return items[i];
        }

        int size() {
            return size;
        }
    }

    /** Open-addressing set of non-negative longs. */
    private static final class LongSet {
        private long[] slots = new long[1 << 16];
        private int size;

        LongSet() {
            Arrays.fill(slots, -1);
        }

        private int slot(long key, long[] table) {
            int mask = table.length - 1;
            int i = (int) ((key * 0x9E3779B97F4A7C15L) >>> 40) & mask;
            while (table[i] != -1 && table[i] != key) {
                i = (i + 1) & mask;
            }
            return i;
        }

        boolean contains(long key) {
            return slots[slot(key, slots)] == key;
        }

        boolean add(long key) {
            int i = slot(key, slots);
            if (slots[i] == key) {
                return false;
            }
            slots[i] = key;
            if (++size * 2 > slots.length) {
                grow();
            }
            return true;
        }

        private void grow() {
            long[] bigger = new long[slots.length * 2];
            Arrays.fill(bigger, -1);
            for (long key : slots) {
                if (key != -1) {
                    bigger[slot(key, bigger)] = key;
                }
            }
            slots = bigger;
        }
    }

    public static void main(String[] args) throws IOException {
        String text = Files.readString(Path.of(args.length > 0 ? args[0] : "../input.txt"));
        long part1 = 1;
        long part2 = 1;
        for (String block : text.replace("\r", "").strip().split("\n\n")) {
            Region region = Region.parse(block.strip());
            part1 *= minTotalMoves(region);
            part2 *= minBroadcastMoves(region);
        }
        System.out.println("Part 1: " + part1);
        System.out.println("Part 2: " + part2);
    }
}
