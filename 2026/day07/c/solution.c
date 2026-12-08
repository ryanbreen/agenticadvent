#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/*
 * Every instruction is a linear equation over the unknown coordinates:
 *   P is at c        ->  P = c
 *   P is d from Q    ->  P - Q = d
 *   P is between A B ->  2P - A - B = 0
 * Names can be defined more than once, so the equations constrain each other
 * (two midpoints of the same name force their endpoints to coincide). We
 * solve the whole system by Gauss-Jordan elimination; x and y share the same
 * coefficients, so they ride along as two right-hand-side columns.
 */

enum { MAX_VARS = 1024, MAX_EQS = 1024, TABLE_SIZE = 4096, NAME_LEN = 16 };
enum { RHS_X = MAX_VARS, RHS_Y = MAX_VARS + 1, COLS = MAX_VARS + 2 };

#define EPS 1e-9

static char names[MAX_VARS][NAME_LEN];
static int table[TABLE_SIZE]; /* open-addressing hash: index + 1, 0 = empty */
static int nvars;
static int neqs;
static double mat[MAX_EQS][COLS];

static unsigned hash(const char *s)
{
    unsigned h = 5381;
    while (*s)
        h = h * 33 + (unsigned char)*s++;
    return h;
}

static int intern(const char *name)
{
    unsigned slot = hash(name) % TABLE_SIZE;
    while (table[slot]) {
        if (strcmp(names[table[slot] - 1], name) == 0)
            return table[slot] - 1;
        slot = (slot + 1) % TABLE_SIZE;
    }
    if (nvars == MAX_VARS) {
        fprintf(stderr, "Too many locations\n");
        exit(1);
    }
    strncpy(names[nvars], name, NAME_LEN - 1);
    table[slot] = ++nvars;
    return nvars - 1;
}

static void parse_line(const char *line)
{
    char name[NAME_LEN], a[NAME_LEN], b[NAME_LEN];
    long x, y;
    double *row;

    if (neqs == MAX_EQS) {
        fprintf(stderr, "Too many instructions\n");
        exit(1);
    }
    row = mat[neqs];

    if (sscanf(line, "%15s is at %ld,%ld", name, &x, &y) == 3) {
        row[intern(name)] += 1;
    } else if (sscanf(line, "%15s is %ld,%ld from %15s", name, &x, &y, a) == 4) {
        row[intern(name)] += 1;
        row[intern(a)] -= 1;
    } else if (sscanf(line, "%15s is between %15s and %15s", name, a, b) == 3) {
        x = y = 0;
        row[intern(name)] += 2;
        row[intern(a)] -= 1;
        row[intern(b)] -= 1;
    } else {
        return;
    }
    row[RHS_X] = (double)x;
    row[RHS_Y] = (double)y;
    neqs++;
}

/* Gauss-Jordan with partial pivoting; pivot_row[v] is the row solving v. */
static void eliminate(int *pivot_row)
{
    int rank = 0;

    for (int v = 0; v < nvars; v++) {
        int best = rank;
        for (int r = rank + 1; r < neqs; r++)
            if (fabs(mat[r][v]) > fabs(mat[best][v]))
                best = r;
        if (rank >= neqs || fabs(mat[best][v]) < EPS) {
            pivot_row[v] = -1;
            continue;
        }

        if (best != rank) {
            double tmp[COLS];
            memcpy(tmp, mat[best], sizeof tmp);
            memcpy(mat[best], mat[rank], sizeof tmp);
            memcpy(mat[rank], tmp, sizeof tmp);
        }

        double *pivot = mat[rank];
        double inv = 1.0 / pivot[v];
        for (int c = v; c < nvars; c++)
            pivot[c] *= inv;
        pivot[RHS_X] *= inv;
        pivot[RHS_Y] *= inv;

        for (int r = 0; r < neqs; r++) {
            double f = mat[r][v];
            if (r == rank || fabs(f) < EPS)
                continue;
            for (int c = v; c < nvars; c++)
                mat[r][c] -= f * pivot[c];
            mat[r][RHS_X] -= f * pivot[RHS_X];
            mat[r][RHS_Y] -= f * pivot[RHS_Y];
        }
        pivot_row[v] = rank++;
    }
}

/* A variable is determined when its solved row has no free variables left. */
static void print_answer(const char *label, const char *name, const int *pivot_row)
{
    int v = intern(name);
    int r = pivot_row[v];

    if (r >= 0)
        for (int c = 0; c < nvars; c++)
            if (c != v && fabs(mat[r][c]) > EPS)
                r = -1;

    if (r < 0)
        printf("%s: undetermined\n", label);
    else
        printf("%s: %.0f,%.0f\n", label, mat[r][RHS_X], mat[r][RHS_Y]);
}

int main(void)
{
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }

    char line[128];
    while (fgets(line, sizeof line, fp))
        parse_line(line);
    fclose(fp);

    int pivot_row[MAX_VARS];
    eliminate(pivot_row);

    print_answer("Part 1", "SHOVEL", pivot_row);
    print_answer("Part 2", "X", pivot_row);
    return 0;
}
