#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Smallest p such that repeating a length-p pattern can match every known
 * character of s[0..n). Unknown characters ('?') match anything. */
static size_t min_period(const char *s, size_t n, char *slot)
{
    if (n == 0)
        return 1;
    for (size_t p = 1; p < n; p++) {
        memset(slot, 0, p);
        size_t i;
        for (i = 0; i < n; i++) {
            char c = s[i];
            if (c == '?')
                continue;
            char *cell = &slot[i % p];
            if (*cell == 0)
                *cell = c;
            else if (*cell != c)
                break;
        }
        if (i == n)
            return p;
    }
    return n;
}

int main(void)
{
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        perror("../input.txt");
        return 1;
    }

    size_t cap = 1 << 16, all_len = 0;
    char *all = malloc(cap);
    char *slot = malloc(cap);
    if (!all || !slot)
        return 1;

    char line[256];
    long part1 = 0;
    while (fgets(line, sizeof line, fp)) {
        size_t n = strcspn(line, "\r\n");
        if (n == 0)
            continue;
        part1 += (long)min_period(line, n, slot);
        if (all_len + n > cap) {
            cap *= 2;
            all = realloc(all, cap);
            slot = realloc(slot, cap);
            if (!all || !slot)
                return 1;
        }
        memcpy(all + all_len, line, n);
        all_len += n;
    }
    fclose(fp);

    printf("Part 1: %ld\n", part1);
    printf("Part 2: %zu\n", min_period(all, all_len, slot));
    free(all);
    free(slot);
    return 0;
}
