#include <stdio.h>
#include <stdlib.h>

#define MAX_SIDE 256

typedef struct {
    int row, col;
} Point;

static char grid[MAX_SIDE][MAX_SIDE];
static Point trees[MAX_SIDE * MAX_SIDE];
static int rows, cols, ntrees;

static int is_tree(int r, int c)
{
    return r >= 0 && r < rows && c >= 0 && c < cols && grid[r][c] == '#';
}

static int load(const char *path)
{
    FILE *fp = fopen(path, "r");
    if (!fp)
        return -1;

    char line[MAX_SIDE + 2];
    while (rows < MAX_SIDE && fgets(line, sizeof line, fp)) {
        int c = 0;
        for (; c < MAX_SIDE && (line[c] == '#' || line[c] == '.'); c++) {
            grid[rows][c] = line[c];
            if (line[c] == '#')
                trees[ntrees++] = (Point){rows, c};
        }
        if (c == 0)
            continue;
        if (c > cols)
            cols = c;
        rows++;
    }
    fclose(fp);
    return 0;
}

/* Squares aligned to the grid: anchor at the top-left corner. */
static long count_aligned(void)
{
    long count = 0;
    for (int i = 0; i < ntrees; i++) {
        int r = trees[i].row, c = trees[i].col;
        for (int d = 1; r + d < rows && c + d < cols; d++)
            count += is_tree(r, c + d) && is_tree(r + d, c) && is_tree(r + d, c + d);
    }
    return count;
}

/*
 * Squares at any rotation: every ordered pair of trees is a candidate edge;
 * the other two corners lie one edge-length away at a right angle. Each square
 * is found once per edge, traversed in a consistent direction, so four times.
 */
static long count_any(void)
{
    long count = 0;
    for (int i = 0; i < ntrees; i++) {
        for (int j = 0; j < ntrees; j++) {
            if (i == j)
                continue;
            int dr = trees[j].row - trees[i].row;
            int dc = trees[j].col - trees[i].col;
            int r3 = trees[j].row + dc, c3 = trees[j].col - dr;
            int r4 = trees[i].row + dc, c4 = trees[i].col - dr;
            count += is_tree(r3, c3) && is_tree(r4, c4);
        }
    }
    return count / 4;
}

int main(void)
{
    if (load("../input.txt") < 0) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }
    printf("Part 1: %ld\n", count_aligned());
    printf("Part 2: %ld\n", count_any());
    return 0;
}
