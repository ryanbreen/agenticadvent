#include <stdio.h>
#include <stdlib.h>

#define MAX_ID 1000
#define TOP 3

static unsigned long product_extreme(const int *counts, int most) {
    int used[MAX_ID] = {0};
    unsigned long product = 1;

    for (int k = 0; k < TOP; k++) {
        int best = -1;
        for (int id = 0; id < MAX_ID; id++) {
            if (used[id] || counts[id] == 0) {
                continue;
            }
            if (best < 0 || (most ? counts[id] > counts[best] : counts[id] < counts[best])) {
                best = id;
            }
        }
        if (best < 0) {
            break;
        }
        used[best] = 1;
        product *= (unsigned long)best;
    }
    return product;
}

int main(void) {
    FILE *fp = fopen("../input.txt", "r");
    if (!fp) {
        perror("../input.txt");
        return 1;
    }

    int counts[MAX_ID] = {0};
    int id;
    while (fscanf(fp, "%d", &id) == 1) {
        if (id >= 0 && id < MAX_ID) {
            counts[id]++;
        }
    }
    fclose(fp);

    printf("Part 1: %lu\n", product_extreme(counts, 1));
    printf("Part 2: %lu\n", product_extreme(counts, 0));
    return 0;
}
