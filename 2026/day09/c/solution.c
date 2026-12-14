#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Directions: 0 up, 1 right, 2 down, 3 left; the opposite of d is d ^ 2. */
enum { UNKNOWN, ON, OFF };
enum { T_EDGE, T_JOIN, T_CLOSE };

#define MAX_CELLS 40000

static const int DR[4] = {-1, 0, 1, 0};
static const int DC[4] = {0, 1, 0, -1};

typedef struct {
    int kind, a, b, c, d;
} Trail;

static int h, w, n, cells;
static char grid[MAX_CELLS];
static int nb[MAX_CELLS][4];
static unsigned char st[MAX_CELLS][4];
static int other[MAX_CELLS];
static int on_edges;
static int loop_check;

static Trail *trail;
static int trail_len, trail_cap;
static int *queue;
static int queue_len;

static void push_trail(Trail t)
{
    if (trail_len == trail_cap) {
        trail_cap = trail_cap ? trail_cap * 2 : 1 << 16;
        trail = realloc(trail, trail_cap * sizeof *trail);
        if (!trail) exit(1);
    }
    trail[trail_len++] = t;
}

static int count_state(int i, int s)
{
    int k = 0;
    for (int d = 0; d < 4; d++) k += st[i][d] == s;
    return k;
}

static int join(int u, int v)
{
    int a = other[u], b = other[v];
    on_edges++;
    if (a == v) {
        push_trail((Trail){T_CLOSE, 0, 0, 0, 0});
        return !loop_check || on_edges == cells;
    }
    push_trail((Trail){T_JOIN, a, b, other[a], other[b]});
    other[a] = b;
    other[b] = a;
    return 1;
}

static int set_edge(int i, int d, int val)
{
    int cur = st[i][d];
    if (cur == val) return 1;
    if (cur != UNKNOWN) return 0;
    int j = nb[i][d];
    if (val == ON && (count_state(i, ON) >= 2 || count_state(j, ON) >= 2)) return 0;
    st[i][d] = st[j][d ^ 2] = val;
    push_trail((Trail){T_EDGE, i, d, j, 0});
    queue[queue_len++] = i;
    queue[queue_len++] = j;
    return val == OFF || join(i, j);
}

static void undo_to(int mark)
{
    queue_len = 0;
    while (trail_len > mark) {
        Trail t = trail[--trail_len];
        switch (t.kind) {
        case T_EDGE:
            st[t.a][t.b] = st[t.c][t.b ^ 2] = UNKNOWN;
            break;
        case T_JOIN:
            other[t.a] = t.c;
            other[t.b] = t.d;
            on_edges--;
            break;
        default:
            on_edges--;
        }
    }
}

static int propagate(void)
{
    while (queue_len) {
        int i = queue[--queue_len];
        int on = count_state(i, ON), unk = count_state(i, UNKNOWN);
        if (on > 2 || on + unk < 2) return 0;
        if (!unk || (on < 2 && on + unk > 2)) continue;
        int val = on == 2 ? OFF : ON;
        for (int d = 0; d < 4; d++)
            if (st[i][d] == UNKNOWN && !set_edge(i, d, val)) return 0;
    }
    return 1;
}

static const char SHAPES[] = "|-F7LJ";
static const int SHAPE_MASK[] = {5, 10, 6, 12, 3, 9};
static const int SHAPE_COST[] = {2, 3, 5, 7, 11, 13};

static int shape_of(int i)
{
    int mask = 0;
    for (int d = 0; d < 4; d++)
        if (st[i][d] == ON) mask |= 1 << d;
    for (int s = 0; s < 6; s++)
        if (SHAPE_MASK[s] == mask) return s;
    return -1;
}

static unsigned long long print_time(void)
{
    unsigned long long total = 0;
    for (int i = 0; i < n; i++) {
        int s = grid[i] == '#' ? -1 : shape_of(i);
        if (s >= 0) total += (unsigned long long)SHAPE_COST[s] * (1 + i / w + 1000 * (i % w));
    }
    return total;
}

static int load(const char *path)
{
    FILE *fp = fopen(path, "r");
    if (!fp) return 0;
    char line[1024];
    while (fgets(line, sizeof line, fp)) {
        size_t len = strcspn(line, "\r\n");
        if (!len) continue;
        w = (int)len;
        if ((h + 1) * w > MAX_CELLS) return 0;
        memcpy(grid + h++ * w, line, len);
    }
    fclose(fp);
    n = h * w;
    return n > 0;
}

static void build(void)
{
    for (int i = 0; i < n; i++) {
        if (grid[i] != '#') cells++;
        for (int d = 0; d < 4; d++) {
            int r = i / w + DR[d], c = i % w + DC[d];
            int j = (r < 0 || c < 0 || r >= h || c >= w) ? -1 : r * w + c;
            if (j >= 0 && (grid[i] == '#' || grid[j] == '#')) j = -1;
            nb[i][d] = j;
            st[i][d] = j < 0 ? OFF : UNKNOWN;
        }
        other[i] = i;
    }
}

static int seed(void)
{
    for (int i = 0; i < n; i++) {
        const char *p = grid[i] == '#' ? NULL : strchr(SHAPES, grid[i]);
        if (p && *p)
            for (int d = 0; d < 4; d++)
                if (!set_edge(i, d, SHAPE_MASK[p - SHAPES] >> d & 1 ? ON : OFF)) return 0;
        if (grid[i] != '#') queue[queue_len++] = i;
    }
    return propagate();
}

/* Pick an unknown edge, preferring cells that already have one trace. */
static int pick(int *cell, int *dir)
{
    int found = 0;
    for (int i = 0; i < n; i++) {
        if (grid[i] == '#' || !count_state(i, UNKNOWN)) continue;
        if (!found || count_state(i, ON) == 1) {
            *cell = i;
            found = 1;
            if (count_state(i, ON) == 1) break;
        }
    }
    if (!found) return 0;
    for (*dir = 0; st[*cell][*dir] != UNKNOWN; (*dir)++) {}
    return 1;
}

static int solve(void)
{
    int i, d;
    if (!pick(&i, &d)) return on_edges == cells;
    for (int val = ON; val <= OFF; val++) {
        int mark = trail_len;
        if (set_edge(i, d, val) && propagate() && solve()) return 1;
        undo_to(mark);
    }
    return 0;
}

int main(void)
{
    if (!load("../input.txt")) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }
    queue = malloc(8 * (size_t)n * sizeof *queue);
    if (!queue) return 1;
    build();
    if (!seed()) {
        fprintf(stderr, "Contradiction in input\n");
        return 1;
    }
    printf("Part 1: %llu\n", print_time());

    loop_check = 1;
    if (!solve()) {
        fprintf(stderr, "No single loop exists\n");
        return 1;
    }
    printf("Part 2: %llu\n", print_time());
    return 0;
}
