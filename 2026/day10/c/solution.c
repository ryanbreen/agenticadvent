#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_ROBOTS 16
#define MAX_CELLS 8192
#define MAX_LINE 256

typedef struct {
    int w, h, n;
    char cell[MAX_CELLS];
    uint16_t robot[MAX_ROBOTS];
} Region;

typedef struct {
    uint16_t pos[MAX_ROBOTS]; /* sorted: robots are interchangeable */
} State;

static int parse_region(FILE *fp, Region *r)
{
    char line[MAX_LINE];
    memset(r, 0, sizeof *r);
    while (fgets(line, sizeof line, fp)) {
        size_t len = strcspn(line, "\r\n");
        if (len == 0) {
            if (r->h > 0)
                break;
            continue;
        }
        r->w = (int)len;
        for (int x = 0; x < r->w; x++) {
            char c = line[x];
            if (c == '@')
                r->robot[r->n++] = (uint16_t)(r->h * r->w + x);
            r->cell[r->h * r->w + x] = c == '#' ? '#' : c == 'S' ? 'S' : '.';
        }
        r->h++;
    }
    return r->h > 0;
}

/* Breadth-first distances from a set of source cells; -1 where unreachable. */
static void bfs(const Region *r, const int *src, int nsrc, int *dist)
{
    static uint16_t queue[MAX_CELLS];
    const int step[4] = {1, -1, r->w, -r->w};
    int head = 0, tail = 0;

    for (int i = 0; i < r->w * r->h; i++)
        dist[i] = -1;
    for (int i = 0; i < nsrc; i++) {
        dist[src[i]] = 0;
        queue[tail++] = (uint16_t)src[i];
    }
    while (head < tail) {
        int p = queue[head++];
        for (int d = 0; d < 4; d++) {
            int q = p + step[d];
            if (r->cell[q] != '#' && dist[q] < 0) {
                dist[q] = dist[p] + 1;
                queue[tail++] = (uint16_t)q;
            }
        }
    }
}

static int find_shelters(const Region *r, int *shelters)
{
    int ns = 0;
    for (int i = 0; i < r->w * r->h; i++)
        if (r->cell[i] == 'S')
            shelters[ns++] = i;
    return ns;
}

/* Part 1: each robot walks alone; pick the cheapest one-to-one assignment to shelters. */
static long assign_cost(const Region *r)
{
    int shelters[MAX_ROBOTS], ns = find_shelters(r, shelters);
    long cost[MAX_ROBOTS][MAX_ROBOTS];
    static int dist[MAX_CELLS];

    for (int i = 0; i < r->n; i++) {
        int src = r->robot[i];
        bfs(r, &src, 1, dist);
        for (int j = 0; j < ns; j++)
            cost[i][j] = dist[shelters[j]] < 0 ? 1L << 30 : dist[shelters[j]];
    }

    /* dp[mask]: cheapest way to place the first popcount(mask) robots on the shelters in mask. */
    const long inf = 1L << 50;
    size_t full = (size_t)1 << ns;
    long *dp = malloc(full * sizeof *dp);
    for (size_t m = 0; m < full; m++)
        dp[m] = inf;
    dp[0] = 0;
    for (size_t m = 0; m < full; m++) {
        int i = __builtin_popcountll(m);
        if (i >= r->n || dp[m] == inf)
            continue;
        for (int j = 0; j < ns; j++) {
            size_t nm = m | (size_t)1 << j;
            if (nm != m && dp[m] + cost[i][j] < dp[nm])
                dp[nm] = dp[m] + cost[i][j];
        }
    }
    long best = dp[full - 1];
    free(dp);
    return best;
}

/* Part 2: A* over joint positions; one instruction moves every robot that can move. */
static int cmp_pos(const void *a, const void *b)
{
    return *(const uint16_t *)a - *(const uint16_t *)b;
}

static int apply(const Region *r, const State *s, int d, State *out)
{
    const int step[4] = {1, -1, r->w, -r->w};
    static uint8_t occ[MAX_CELLS];
    int n = r->n, moved = 0;

    for (int i = 0; i < n; i++)
        occ[s->pos[i]] = 1;
    /* Visit the robots at the front of the move first so followers can advance. */
    for (int k = 0; k < n; k++) {
        int i = step[d] > 0 ? n - 1 - k : k;
        int p = s->pos[i], q = p + step[d];
        if (r->cell[q] != '#' && !occ[q]) {
            occ[p] = 0;
            occ[q] = 1;
            p = q;
            moved = 1;
        }
        out->pos[i] = (uint16_t)p;
    }
    for (int i = 0; i < n; i++)
        occ[s->pos[i]] = occ[out->pos[i]] = 0;
    if (moved)
        qsort(out->pos, n, sizeof out->pos[0], cmp_pos);
    return moved;
}

typedef struct {
    State state;
    int g;
    int used;
} Slot;

typedef struct {
    Slot *slot;
    size_t mask, count;
} Table;

typedef struct {
    State state;
    int g, f;
} Node;

static uint64_t hash_state(const State *s, int n)
{
    uint64_t h = 1469598103934665603ULL;
    for (int i = 0; i < n; i++)
        h = (h ^ s->pos[i]) * 1099511628211ULL;
    return h ^ (h >> 29);
}

static Slot *table_find(Table *t, const State *s, int n)
{
    size_t i = hash_state(s, n) & t->mask;
    while (t->slot[i].used && memcmp(t->slot[i].state.pos, s->pos, n * sizeof s->pos[0]) != 0)
        i = (i + 1) & t->mask;
    return &t->slot[i];
}

static void table_grow(Table *t, int n)
{
    Slot *old = t->slot;
    size_t old_size = t->mask + 1;

    t->mask = old_size * 2 - 1;
    t->slot = calloc(t->mask + 1, sizeof *t->slot);
    for (size_t i = 0; i < old_size; i++)
        if (old[i].used)
            *table_find(t, &old[i].state, n) = old[i];
    free(old);
}

typedef struct {
    Node *item;
    size_t len, cap;
} Heap;

static void heap_push(Heap *h, Node x)
{
    if (h->len == h->cap) {
        h->cap = h->cap ? h->cap * 2 : 1024;
        h->item = realloc(h->item, h->cap * sizeof *h->item);
    }
    size_t i = h->len++;
    while (i > 0 && h->item[(i - 1) / 2].f > x.f) {
        h->item[i] = h->item[(i - 1) / 2];
        i = (i - 1) / 2;
    }
    h->item[i] = x;
}

static Node heap_pop(Heap *h)
{
    Node top = h->item[0], x = h->item[--h->len];
    size_t i = 0;
    for (;;) {
        size_t c = 2 * i + 1;
        if (c >= h->len)
            break;
        if (c + 1 < h->len && h->item[c + 1].f < h->item[c].f)
            c++;
        if (h->item[c].f >= x.f)
            break;
        h->item[i] = h->item[c];
        i = c;
    }
    if (h->len > 0)
        h->item[i] = x;
    return top;
}

/* Admissible: every robot needs at least its distance to the nearest shelter. */
static int lower_bound(const Region *r, const State *s, const int *nearest)
{
    int h = 0;
    for (int i = 0; i < r->n; i++)
        if (nearest[s->pos[i]] > h)
            h = nearest[s->pos[i]];
    return h;
}

static long broadcast_cost(const Region *r)
{
    int shelters[MAX_ROBOTS], ns = find_shelters(r, shelters);
    static int nearest[MAX_CELLS];
    bfs(r, shelters, ns, nearest);

    Table table = {calloc(1 << 12, sizeof(Slot)), (1 << 12) - 1, 0};
    Heap heap = {0};
    long result = -1;

    Node start = {.g = 0};
    memcpy(start.state.pos, r->robot, sizeof start.state.pos);
    qsort(start.state.pos, r->n, sizeof start.state.pos[0], cmp_pos);
    start.f = lower_bound(r, &start.state, nearest);
    *table_find(&table, &start.state, r->n) = (Slot){start.state, 0, 1};
    table.count = 1;
    heap_push(&heap, start);

    while (heap.len > 0) {
        Node cur = heap_pop(&heap);
        if (table_find(&table, &cur.state, r->n)->g < cur.g)
            continue;
        if (cur.f == cur.g) {
            result = cur.g;
            break;
        }
        for (int d = 0; d < 4; d++) {
            Node next = {.g = cur.g + 1};
            if (!apply(r, &cur.state, d, &next.state))
                continue;
            if (table.count * 2 > table.mask)
                table_grow(&table, r->n);
            Slot *slot = table_find(&table, &next.state, r->n);
            if (slot->used && slot->g <= next.g)
                continue;
            if (!slot->used)
                table.count++;
            *slot = (Slot){next.state, next.g, 1};
            next.f = next.g + lower_bound(r, &next.state, nearest);
            heap_push(&heap, next);
        }
    }
    free(table.slot);
    free(heap.item);
    return result;
}

int main(void)
{
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }

    static Region region;
    long part1 = 1, part2 = 1;
    while (parse_region(fp, &region)) {
        part1 *= assign_cost(&region);
        part2 *= broadcast_cost(&region);
    }
    fclose(fp);

    printf("Part 1: %ld\n", part1);
    printf("Part 2: %ld\n", part2);
    return 0;
}
