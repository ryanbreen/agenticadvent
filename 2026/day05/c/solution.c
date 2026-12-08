#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_BUTTONS 32
#define MAX_PRESSES 3
#define SCREEN_LIMIT 9999

enum kind { APPEND, MULTIPLY, DIVIDE, REPLACE, OCT, BKSP };

struct button {
    enum kind kind;
    int a, b;
};

static int parse_buttons(const char *text, struct button *out)
{
    int n = 0;
    for (const char *p = strchr(text, '['); p && n < MAX_BUTTONS; p = strchr(p + 1, '[')) {
        struct button *btn = &out[n];
        int a, b;
        if (sscanf(p, "[*%d]", &a) == 1) {
            *btn = (struct button){MULTIPLY, a, 0};
        } else if (sscanf(p, "[/%d]", &a) == 1) {
            *btn = (struct button){DIVIDE, a, 0};
        } else if (sscanf(p, "[%d->%d]", &a, &b) == 2) {
            *btn = (struct button){REPLACE, a, b};
        } else if (strncmp(p, "[oct]", 5) == 0) {
            *btn = (struct button){OCT, 0, 0};
        } else if (strncmp(p, "[bksp]", 6) == 0) {
            *btn = (struct button){BKSP, 0, 0};
        } else if (sscanf(p, "[%d]", &a) == 1) {
            *btn = (struct button){APPEND, a, 0};
        } else {
            continue;
        }
        n++;
    }
    return n;
}

static unsigned long long press(const struct button *btn, unsigned long long v)
{
    switch (btn->kind) {
    case APPEND:
        return v * 10 + btn->a;
    case MULTIPLY:
        return v * btn->a;
    case DIVIDE:
        return v / btn->a;
    case BKSP:
        return v / 10;
    case OCT: {
        unsigned long long r = 0, scale = 1;
        for (; v; v >>= 3, scale *= 10)
            r += (v & 7) * scale;
        return r;
    }
    case REPLACE: {
        unsigned long long r = 0, scale = 1;
        do {
            int d = v % 10;
            r += (d == btn->a ? btn->b : d) * scale;
            v /= 10;
            scale *= 10;
        } while (v);
        return r;
    }
    }
    return v;
}

static int cmp_u64(const void *x, const void *y)
{
    unsigned long long a = *(const unsigned long long *)x;
    unsigned long long b = *(const unsigned long long *)y;
    return (a > b) - (a < b);
}

static unsigned long long part1(const struct button *btns, int n)
{
    size_t cap = 1, total = 1;
    for (int i = 0; i < MAX_PRESSES; i++)
        cap *= (size_t)n, total += cap;
    unsigned long long *vals = malloc(total * sizeof *vals);
    size_t count = 1, start = 0;
    vals[0] = 0;
    for (int level = 0; level < MAX_PRESSES; level++) {
        size_t end = count;
        for (size_t i = start; i < end; i++)
            for (int j = 0; j < n; j++)
                vals[count++] = press(&btns[j], vals[i]);
        start = end;
    }
    qsort(vals, count, sizeof *vals, cmp_u64);
    unsigned long long sum = 0;
    for (size_t i = 0; i < count; i++)
        if (i == 0 || vals[i] != vals[i - 1])
            sum += vals[i];
    free(vals);
    return sum;
}

static unsigned long long part2(const struct button *btns, int n)
{
    static unsigned char seen[SCREEN_LIMIT + 1];
    static int queue[SCREEN_LIMIT + 1];
    int head = 0, tail = 0;
    unsigned long long sum = 0;
    seen[0] = 1;
    queue[tail++] = 0;
    while (head < tail) {
        int v = queue[head++];
        sum += (unsigned long long)v;
        for (int j = 0; j < n; j++) {
            unsigned long long next = press(&btns[j], (unsigned long long)v);
            if (next <= SCREEN_LIMIT && !seen[next]) {
                seen[next] = 1;
                queue[tail++] = (int)next;
            }
        }
    }
    return sum;
}

int main(void)
{
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }
    char line[1024];
    if (!fgets(line, sizeof line, fp)) {
        fprintf(stderr, "Empty input\n");
        fclose(fp);
        return 1;
    }
    fclose(fp);

    struct button btns[MAX_BUTTONS];
    int n = parse_buttons(line, btns);

    printf("Part 1: %llu\n", part1(btns, n));
    printf("Part 2: %llu\n", part2(btns, n));
    return 0;
}
