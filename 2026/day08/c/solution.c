#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define MAX_SEED 64
#define PART2_OFFSET 100000000000000ULL

/* Length of the string after `steps` steps. */
static uint64_t length_after(uint64_t seed_len, uint64_t steps) {
    return seed_len + steps * (steps + 1) / 2;
}

/* Smallest step N whose result contains 0-indexed position p. */
static uint64_t step_covering(uint64_t seed_len, uint64_t p) {
    uint64_t n = (uint64_t)((sqrt(8.0 * (double)(p - seed_len) + 1.0) - 1.0) / 2.0);
    while (n > 1 && length_after(seed_len, n - 1) > p) n--;
    while (length_after(seed_len, n) <= p) n++;
    return n;
}

/*
 * Letter at 0-indexed position p of the extended string. A position added at
 * step N is a reversed copy of the N letters starting at index N-1, so follow
 * it back to an earlier position until it lands inside the seed.
 */
static char letter_at(const char *seed, uint64_t seed_len, uint64_t p) {
    while (p >= seed_len) {
        uint64_t n = step_covering(seed_len, p);
        uint64_t k = p - length_after(seed_len, n - 1);
        p = 2 * n - 2 - k;
    }
    return seed[p];
}

static void print_password(const char *label, const char *seed, uint64_t seed_len,
                           uint64_t start, int len) {
    char out[MAX_SEED + 1];
    for (int i = 0; i < len; i++)
        out[i] = letter_at(seed, seed_len, start - 1 + (uint64_t)i);
    out[len] = '\0';
    printf("%s: %s\n", label, out);
}

int main(void) {
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        fprintf(stderr, "Error opening input file\n");
        return 1;
    }

    char seed[MAX_SEED];
    unsigned long long start;
    int len;
    if (fscanf(fp, "Seed: %63s Password start: %llu Password length: %d", seed, &start, &len) != 3
        || len < 0 || len > MAX_SEED) {
        fprintf(stderr, "Bad input\n");
        fclose(fp);
        return 1;
    }
    fclose(fp);

    uint64_t seed_len = strlen(seed);
    print_password("Part 1", seed, seed_len, start, len);
    print_password("Part 2", seed, seed_len, start + PART2_OFFSET, len);
    return 0;
}
