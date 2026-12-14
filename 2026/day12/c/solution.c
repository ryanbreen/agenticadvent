// Advent of Code 2026, day 12: Unfathomable Workshop.
//
// Every room is a "tile" with at most one usable doorway per side. A block of
// 19x19 tiles is itself a tile with at most one usable doorway per side, so
// each recursion level collapses to a 4x4 matrix of door-to-door distances.
// Dijkstra over the 19x19 grid of sub-tiles builds the next level up.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define N 19
#define EXPANSIONS 8
#define START_ROOM 'T'
#define INPUT_PATH "../input.txt"
#define INF (INT64_MAX / 4)

enum { NORTH, SOUTH, WEST, EAST, SIDES };

static const int DROW[SIDES] = {-1, 1, 0, 0};
static const int DCOL[SIDES] = {0, 0, -1, 1};

// A tile has one doorway per side at offset pos[s] along that side (-1 if the
// side is closed) and d[a][b] is the walking distance between doorways.
typedef struct {
    int64_t pos[SIDES];
    int64_t d[SIDES][SIDES];
} Tile;

typedef struct {
    char recursive[N][N + 1];
    char mundane[N][N + 1];
    int present;
} Room;

typedef struct {
    int64_t dist;
    int node;
} HeapItem;

static void die(const char *msg) {
    fprintf(stderr, "%s\n", msg);
    exit(1);
}

static void read_rows(FILE *f, char rows[N][N + 1]) {
    char line[256];
    for (int r = 0; r < N;) {
        if (!fgets(line, sizeof line, f)) die("truncated room");
        if (line[0] == '\n' || line[0] == '\r') continue;
        memcpy(rows[r], line, N);
        rows[r][N] = '\0';
        r++;
    }
}

static void parse_rooms(const char *path, Room rooms[256]) {
    FILE *f = fopen(path, "r");
    if (!f) {
        perror(path);
        exit(1);
    }
    char line[256];
    while (fgets(line, sizeof line, f)) {
        if (strncmp(line, "Room \"", 6) != 0) continue;
        Room *room = &rooms[(unsigned char)line[6]];
        read_rows(f, room->recursive);
        read_rows(f, room->mundane);
        room->present = 1;
    }
    fclose(f);
}

// Shortest distances over open cells of a room from (sr, sc).
static void flood(const char grid[N][N + 1], int sr, int sc, int dist[N][N]) {
    int queue[N * N][2];
    int head = 0, tail = 0;
    for (int r = 0; r < N; r++)
        for (int c = 0; c < N; c++) dist[r][c] = -1;
    dist[sr][sc] = 0;
    queue[tail][0] = sr;
    queue[tail++][1] = sc;
    while (head < tail) {
        int r = queue[head][0], c = queue[head][1];
        head++;
        for (int s = 0; s < SIDES; s++) {
            int nr = r + DROW[s], nc = c + DCOL[s];
            if (nr < 0 || nr >= N || nc < 0 || nc >= N) continue;
            if (grid[nr][nc] != '.' || dist[nr][nc] >= 0) continue;
            dist[nr][nc] = dist[r][c] + 1;
            queue[tail][0] = nr;
            queue[tail++][1] = nc;
        }
    }
}

// Level 0: the mundane room itself. Doorways are the open cells on its edge.
static Tile room_tile(const Room *room) {
    int door[SIDES][2];
    for (int s = 0; s < SIDES; s++) door[s][0] = door[s][1] = -1;
    for (int i = 0; i < N; i++) {
        if (room->mundane[0][i] == '.') { door[NORTH][0] = 0; door[NORTH][1] = i; }
        if (room->mundane[N - 1][i] == '.') { door[SOUTH][0] = N - 1; door[SOUTH][1] = i; }
        if (room->mundane[i][0] == '.') { door[WEST][0] = i; door[WEST][1] = 0; }
        if (room->mundane[i][N - 1] == '.') { door[EAST][0] = i; door[EAST][1] = N - 1; }
    }

    Tile tile;
    for (int a = 0; a < SIDES; a++) {
        tile.pos[a] = door[a][0] < 0 ? -1 : (a < WEST ? door[a][1] : door[a][0]);
        for (int b = 0; b < SIDES; b++) tile.d[a][b] = INF;
        if (door[a][0] < 0) continue;
        int dist[N][N];
        flood(room->mundane, door[a][0], door[a][1], dist);
        for (int b = 0; b < SIDES; b++) {
            if (door[b][0] >= 0 && dist[door[b][0]][door[b][1]] >= 0)
                tile.d[a][b] = dist[door[b][0]][door[b][1]];
        }
    }
    return tile;
}

static void heap_push(HeapItem *heap, int *size, HeapItem item) {
    int i = (*size)++;
    while (i > 0 && heap[(i - 1) / 2].dist > item.dist) {
        heap[i] = heap[(i - 1) / 2];
        i = (i - 1) / 2;
    }
    heap[i] = item;
}

static HeapItem heap_pop(HeapItem *heap, int *size) {
    HeapItem top = heap[0], last = heap[--(*size)];
    int i = 0;
    for (;;) {
        int child = 2 * i + 1;
        if (child >= *size) break;
        if (child + 1 < *size && heap[child + 1].dist < heap[child].dist) child++;
        if (heap[child].dist >= last.dist) break;
        heap[i] = heap[child];
        i = child;
    }
    heap[i] = last;
    return top;
}

#define NODES (N * N * SIDES)

static int node_id(int r, int c, int s) { return (r * N + c) * SIDES + s; }

// Dijkstra over doorway nodes (row, col, side) of the 19x19 grid of sub-tiles.
static void shortest(const Tile *grid[N][N], int source, int64_t dist[NODES]) {
    static HeapItem heap[4 * NODES + 1];
    int size = 0;
    for (int i = 0; i < NODES; i++) dist[i] = INF;
    dist[source] = 0;
    heap_push(heap, &size, (HeapItem){0, source});
    while (size > 0) {
        HeapItem cur = heap_pop(heap, &size);
        if (cur.dist > dist[cur.node]) continue;
        int s = cur.node % SIDES;
        int c = cur.node / SIDES % N;
        int r = cur.node / SIDES / N;
        const Tile *t = grid[r][c];
        for (int o = 0; o < SIDES; o++) {
            if (o == s || t->d[s][o] >= INF) continue;
            int next = node_id(r, c, o);
            if (cur.dist + t->d[s][o] < dist[next]) {
                dist[next] = cur.dist + t->d[s][o];
                heap_push(heap, &size, (HeapItem){dist[next], next});
            }
        }
        int nr = r + DROW[s], nc = c + DCOL[s];
        if (nr < 0 || nr >= N || nc < 0 || nc >= N) continue;
        const Tile *nt = grid[nr][nc];
        if (nt->pos[s ^ 1] != t->pos[s]) continue;
        int next = node_id(nr, nc, s ^ 1);
        if (cur.dist + 1 < dist[next]) {
            dist[next] = cur.dist + 1;
            heap_push(heap, &size, (HeapItem){dist[next], next});
        }
    }
}

// Collapse the 19x19 block named by `room` into a tile. `span` is the width of
// one sub-tile in cells.
static Tile block_tile(const Room *room, const Tile tiles[256], int64_t span) {
    const Tile *grid[N][N];
    for (int r = 0; r < N; r++)
        for (int c = 0; c < N; c++) grid[r][c] = &tiles[(unsigned char)room->recursive[r][c]];

    // Doorways on the outer edge of the block.
    int edge_node[4 * N], edge_side[4 * N];
    int64_t edge_pos[4 * N];
    int edges = 0;
    for (int r = 0; r < N; r++) {
        for (int c = 0; c < N; c++) {
            for (int s = 0; s < SIDES; s++) {
                int nr = r + DROW[s], nc = c + DCOL[s];
                if (nr >= 0 && nr < N && nc >= 0 && nc < N) continue;
                if (grid[r][c]->pos[s] < 0) continue;
                edge_node[edges] = node_id(r, c, s);
                edge_side[edges] = s;
                edge_pos[edges] = (s < WEST ? c : r) * span + grid[r][c]->pos[s];
                edges++;
            }
        }
    }

    // Keep an edge doorway only if it reaches another one; each side may
    // keep one.
    Tile tile;
    int kept[SIDES];
    for (int s = 0; s < SIDES; s++) {
        tile.pos[s] = -1;
        kept[s] = -1;
        for (int b = 0; b < SIDES; b++) tile.d[s][b] = INF;
    }
    static int64_t dist[4 * N][NODES];
    for (int e = 0; e < edges; e++) shortest(grid, edge_node[e], dist[e]);
    for (int e = 0; e < edges; e++) {
        int reaches = 0;
        for (int f = 0; f < edges; f++) reaches |= f != e && dist[e][edge_node[f]] < INF;
        if (!reaches) continue;
        if (kept[edge_side[e]] >= 0) die("more than one usable doorway on a side");
        kept[edge_side[e]] = e;
        tile.pos[edge_side[e]] = edge_pos[e];
    }
    for (int a = 0; a < SIDES; a++) {
        if (kept[a] < 0) continue;
        tile.d[a][a] = 0;
        for (int b = 0; b < SIDES; b++) {
            if (b != a && kept[b] >= 0) tile.d[a][b] = dist[kept[a]][edge_node[kept[b]]];
        }
    }
    return tile;
}

static int64_t part1(const Room rooms[256]) {
    Tile tiles[256];
    for (int i = 0; i < 256; i++)
        if (rooms[i].present) tiles[i] = room_tile(&rooms[i]);

    int64_t span = N;
    for (int level = 0; level <= EXPANSIONS; level++, span *= N) {
        Tile next[256];
        for (int i = 0; i < 256; i++)
            if (rooms[i].present) next[i] = block_tile(&rooms[i], tiles, span);
        memcpy(tiles, next, sizeof tiles);
    }

    const Tile *top = &tiles[START_ROOM];
    if (top->pos[WEST] < 0 || top->pos[EAST] < 0) die("no way through");
    return top->d[WEST][EAST];
}

static int part2(void) { return 0; }

int main(void) {
    static Room rooms[256];
    parse_rooms(INPUT_PATH, rooms);
    printf("Part 1: %lld\n", (long long)part1(rooms));
    printf("Part 2: %d\n", part2());
    return 0;
}
