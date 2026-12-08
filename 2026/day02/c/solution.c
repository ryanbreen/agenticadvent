#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define COLORS 6

static int color_index(char c) {
    static const char order[] = "roygbv";
    const char *p = memchr(order, c, COLORS);
    return p ? (int)(p - order) : -1;
}

// Distance (1..6) from position `from` to the next waypoint of color `to`.
static int distance(int from, int to) {
    return (to - from + COLORS - 1) % COLORS + 1;
}

int main(void) {
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }

    fseek(fp, 0, SEEK_END);
    long size = ftell(fp);
    rewind(fp);

    char *buf = malloc(size + 1);
    if (!buf || fread(buf, 1, size, fp) != (size_t)size) {
        fprintf(stderr, "Error reading input file\n");
        return 1;
    }
    buf[size] = '\0';
    fclose(fp);

    long counts[COLORS] = {0};
    long part1 = 0;
    int pos = 0;
    for (long i = 0; i < size; i++) {
        int c = color_index(buf[i]);
        if (c < 0) continue;
        counts[c]++;
        part1 += distance(pos, c);
        pos = c;
    }

    // Greedy: from each position, use the color with the largest remaining distance.
    long part2 = 0;
    pos = 0;
    for (int d = COLORS; d >= 1; ) {
        int c = (pos + d) % COLORS;
        if (counts[c] == 0) {
            d--;
            continue;
        }
        // Consume the whole run when staying on the same color (d == 6).
        long n = (d == COLORS) ? counts[c] : 1;
        counts[c] -= n;
        part2 += n * d;
        pos = c;
        d = COLORS;
    }

    printf("Part 1: %ld\n", part1);
    printf("Part 2: %ld\n", part2);
    free(buf);
    return 0;
}
