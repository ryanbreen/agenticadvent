#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_INSTRUCTIONS 1024
#define TARGET 2026

typedef long long i64;

typedef enum { COND_NONE, COND_LT, COND_GT } CondKind;

typedef struct {
    int subtract;  /* 0: acc + x, 1: x - acc */
    i64 x;
    CondKind cond;
    i64 limit;
} Instruction;

typedef struct {
    i64 lo, hi;  /* inclusive */
} Interval;

typedef struct {
    Interval *items;
    size_t len, cap;
} IntervalList;

static void push(IntervalList *list, i64 lo, i64 hi) {
    if (lo > hi) return;
    if (list->len == list->cap) {
        list->cap = list->cap ? list->cap * 2 : 64;
        list->items = realloc(list->items, list->cap * sizeof(Interval));
        if (!list->items) {
            fprintf(stderr, "Out of memory\n");
            exit(1);
        }
    }
    list->items[list->len++] = (Interval){lo, hi};
}

static int compare(const void *a, const void *b) {
    i64 x = ((const Interval *)a)->lo, y = ((const Interval *)b)->lo;
    return (x > y) - (x < y);
}

/* Sort and merge touching intervals in place. */
static void normalize(IntervalList *list) {
    if (list->len < 2) return;
    qsort(list->items, list->len, sizeof(Interval), compare);
    size_t out = 0;
    for (size_t i = 1; i < list->len; i++) {
        if (list->items[i].lo <= list->items[out].hi + 1) {
            if (list->items[i].hi > list->items[out].hi) list->items[out].hi = list->items[i].hi;
        } else {
            list->items[++out] = list->items[i];
        }
    }
    list->len = out + 1;
}

static i64 run(const Instruction *program, size_t n, i64 acc) {
    for (size_t i = 0; i < n; i++) {
        const Instruction *ins = &program[i];
        if ((ins->cond == COND_LT && !(acc < ins->limit)) ||
            (ins->cond == COND_GT && !(acc > ins->limit)))
            continue;
        acc = ins->subtract ? ins->x - acc : acc + ins->x;
    }
    return acc;
}

/* Walk the program backwards, tracking the set of accumulator values that
 * lead to TARGET. Every instruction is a bijection, so the preimage of an
 * interval is at most two disjoint intervals: one from the branch where the
 * instruction ran and one from the branch where it was skipped. */
static i64 count_preimages(const Instruction *program, size_t n) {
    IntervalList cur = {0}, next = {0};
    push(&cur, TARGET, TARGET);

    for (size_t i = n; i-- > 0;) {
        const Instruction *ins = &program[i];
        next.len = 0;
        for (size_t k = 0; k < cur.len; k++) {
            i64 lo = cur.items[k].lo, hi = cur.items[k].hi;

            /* Branch where the instruction ran: invert it, keep x satisfying the condition. */
            i64 a = ins->subtract ? ins->x - hi : lo - ins->x;
            i64 b = ins->subtract ? ins->x - lo : hi - ins->x;
            if (ins->cond == COND_LT && b > ins->limit - 1) b = ins->limit - 1;
            if (ins->cond == COND_GT && a < ins->limit + 1) a = ins->limit + 1;
            push(&next, a, b);

            /* Branch where it was skipped: x == y with the condition false. */
            if (ins->cond == COND_LT && lo < ins->limit) lo = ins->limit;
            if (ins->cond == COND_GT && hi > ins->limit) hi = ins->limit;
            if (ins->cond != COND_NONE) push(&next, lo, hi);
        }
        normalize(&next);
        IntervalList tmp = cur;
        cur = next;
        next = tmp;
    }

    i64 total = 0;
    for (size_t k = 0; k < cur.len; k++) total += cur.items[k].hi - cur.items[k].lo + 1;
    free(cur.items);
    free(next.items);
    return total;
}

static int parse(const char *line, Instruction *ins) {
    memset(ins, 0, sizeof(*ins));
    if (sscanf(line, "acc = acc + %lld", &ins->x) != 1) {
        if (sscanf(line, "acc = %lld - acc", &ins->x) != 1) return 0;
        ins->subtract = 1;
    }
    const char *cond = strstr(line, " if acc ");
    if (cond) {
        char op;
        if (sscanf(cond, " if acc %c %lld", &op, &ins->limit) != 2) return 0;
        ins->cond = op == '<' ? COND_LT : COND_GT;
    }
    return 1;
}

int main(void) {
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }

    static Instruction program[MAX_INSTRUCTIONS];
    size_t n = 0;
    char line[256];
    while (n < MAX_INSTRUCTIONS && fgets(line, sizeof(line), fp)) {
        if (parse(line, &program[n])) n++;
    }
    fclose(fp);

    printf("Part 1: %lld\n", run(program, n, TARGET));
    printf("Part 2: %lld\n", count_preimages(program, n));
    return 0;
}
