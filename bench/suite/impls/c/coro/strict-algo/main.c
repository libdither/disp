#include <stdio.h>
#include <stdlib.h>

typedef struct Stage {
    unsigned int prime;
    struct Stage *next;
} Stage;

int main(int argc, char **argv) {
    int n = (argc > 1) ? atoi(argv[1]) : 100;
    if (n <= 0) return 0;

    Stage *head = NULL;
    Stage *tail = NULL;
    int found = 0;
    unsigned int cand = 2;

    while (found < n) {
        int passed = 1;
        for (Stage *s = head; s != NULL; s = s->next) {
            if (cand % s->prime == 0) {
                passed = 0;
                break;
            }
        }
        if (passed) {
            printf("%u\n", cand);
            Stage *node = (Stage *)malloc(sizeof(Stage));
            if (!node) return 1;
            node->prime = cand;
            node->next = NULL;
            if (tail) {
                tail->next = node;
            } else {
                head = node;
            }
            tail = node;
            found++;
        }
        cand++;
    }

    while (head) {
        Stage *nxt = head->next;
        free(head);
        head = nxt;
    }
    return 0;
}
