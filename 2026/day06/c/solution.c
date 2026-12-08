#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_NODES 4096
#define MAX_DEGREE 4

typedef struct {
    int deg[MAX_NODES];
    int adj[MAX_NODES][MAX_DEGREE];
    int max_id; /* IDs are sparse; unused IDs have degree 0 */
} Graph;

typedef struct {
    int x, y;
} Point;

static Graph g;

static void add_half_edge(int a, int b)
{
    for (int i = 0; i < g.deg[a]; i++)
        if (g.adj[a][i] == b)
            return;
    if (g.deg[a] == MAX_DEGREE) {
        fprintf(stderr, "node %d has too many neighbours\n", a);
        exit(1);
    }
    g.adj[a][g.deg[a]++] = b;
}

static void add_edge(int a, int b)
{
    add_half_edge(a, b);
    add_half_edge(b, a);
    if (a > g.max_id) g.max_id = a;
    if (b > g.max_id) g.max_id = b;
}

static void parse_line(char *line)
{
    char *p;
    long id = strtol(line, &p, 10);
    if (p == line || id <= 0 || id >= MAX_NODES) return;
    while (*p == '-' || *p == ',') {
        char *q;
        long other = strtol(p + 1, &q, 10);
        if (q == p + 1 || other <= 0 || other >= MAX_NODES) break;
        add_edge((int)id, (int)other);
        p = q;
    }
}

static int load(const char *path)
{
    FILE *fp = fopen(path, "r");
    if (!fp) return -1;
    char line[256];
    while (fgets(line, sizeof line, fp))
        parse_line(line);
    fclose(fp);
    return 0;
}

static void bfs(int src, int *dist)
{
    static int queue[MAX_NODES];
    int head = 0, tail = 0;
    for (int i = 0; i <= g.max_id; i++) dist[i] = -1;
    dist[src] = 0;
    queue[tail++] = src;
    while (head < tail) {
        int u = queue[head++];
        for (int i = 0; i < g.deg[u]; i++) {
            int v = g.adj[u][i];
            if (dist[v] < 0) {
                dist[v] = dist[u] + 1;
                queue[tail++] = v;
            }
        }
    }
}

/* Place every node on the grid, relative to an arbitrary corner and axes. */
static int embed(Point *pos)
{
    static int da[MAX_NODES], db[MAX_NODES];
    int nodes = 0;
    for (int i = 1; i <= g.max_id; i++)
        if (g.deg[i] > 0) nodes++;
    int side = (int)lround(sqrt((double)nodes));
    if (side * side != nodes) return -1;

    int a = 0, b = 0;
    for (int i = 1; i <= g.max_id && !a; i++)
        if (g.deg[i] == 2) a = i;
    if (!a) return -1;
    bfs(a, da);
    for (int i = 1; i <= g.max_id && !b; i++)
        if (g.deg[i] == 2 && da[i] == side - 1) b = i;
    if (!b) return -1;
    bfs(b, db);

    for (int i = 1; i <= g.max_id; i++) {
        if (g.deg[i] == 0) continue;
        pos[i].x = (da[i] - db[i] + side - 1) / 2;
        pos[i].y = (da[i] + db[i] - (side - 1)) / 2;
    }
    return side;
}

static Point transform(Point p, int variant)
{
    if (variant & 4) { int t = p.x; p.x = p.y; p.y = t; }
    if (variant & 1) p.x = -p.x;
    if (variant & 2) p.y = -p.y;
    return p;
}

static int same(Point a, Point b) { return a.x == b.x && a.y == b.y; }

static Point sub(Point a, Point b) { return (Point){a.x - b.x, a.y - b.y}; }

static Point add(Point a, Point b) { return (Point){a.x + b.x, a.y + b.y}; }

int main(void)
{
    static Point pos[MAX_NODES];

    if (load("../input.txt") < 0) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }
    int side = embed(pos);
    if (side < 0) {
        fprintf(stderr, "Input is not a square grid\n");
        return 1;
    }

    int mid = (side - 1) / 2;
    int part1 = 0;
    for (int i = 1; i <= g.max_id; i++)
        if (g.deg[i] > 0 && pos[i].x == mid && pos[i].y == mid) part1 = i;
    printf("Part 1: %d\n", part1);

    const Point want[4] = {{0, 0}, {47, 30}, {29, 59}, {56, 35}};
    const int target = 2026;
    if (g.max_id < target) {
        fprintf(stderr, "No light %d\n", target);
        return 1;
    }
    for (int v = 0; v < 8; v++) {
        Point base = transform(pos[1], v);
        Point shift = sub(want[1], base);
        if (!same(add(transform(pos[2], v), shift), want[2]) ||
            !same(add(transform(pos[3], v), shift), want[3]))
            continue;
        Point r = add(transform(pos[target], v), shift);
        printf("Part 2: %d,%d\n", r.x, r.y);
        return 0;
    }
    fprintf(stderr, "No orientation matches\n");
    return 1;
}
