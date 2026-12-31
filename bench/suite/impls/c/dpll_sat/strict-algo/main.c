#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

enum { VARIABLES = 30, CLAUSES = 130 };
typedef struct {
  uint32_t vars, positive;
} Clause;

static int search(const Clause *formula, uint32_t assigned, uint32_t truth) {
  uint32_t before;
  do {
    before = assigned;
    for (int i = 0; i < CLAUSES; i++) {
      Clause c = formula[i];
      if (~(truth ^ c.positive) & assigned & c.vars)
        continue;
      uint32_t free_bits = c.vars & ~assigned;
      if (!free_bits)
        return -1;
      if (!(free_bits & (free_bits - 1))) {
        assigned |= free_bits;
        truth |= free_bits & c.positive;
      }
    }
  } while (assigned != before);
  if (assigned == (1u << VARIABLES) - 1)
    return (int)truth;
  uint32_t bit = (assigned + 1) & ~assigned;
  int model = search(formula, assigned | bit, truth);
  return model < 0 ? search(formula, assigned | bit, truth | bit) : model;
}

int main(int argc, char **argv) {
  int n = argc > 1 ? atoi(argv[1]) : 20, sat = 0;
  uint64_t state = 0x123456789abcdef0ULL, h = 0xcbf29ce484222325ULL;
  for (int i = 0; i < n; i++) {
    Clause formula[CLAUSES] = {0};
    for (int j = 0; j < CLAUSES; j++) {
      for (int k = 0; k < 3;) {
        state = state * 6364136223846793005ULL + 1442695040888963407ULL;
        uint32_t bit = 1u << ((state >> 33) % VARIABLES);
        if (formula[j].vars & bit)
          continue;
        formula[j].vars |= bit;
        if ((state >> 32) & 1)
          formula[j].positive |= bit;
        k++;
      }
    }
    int model = search(formula, 0, 0);
    if (model < 0)
      continue;
    sat++;
    for (int k = 0; k < VARIABLES; k++)
      h = (h ^ ((model >> k) & 1)) * 1099511628211ULL;
  }
  printf("%d %d %016" PRIx64 "\n", sat, n - sat, h);
  return 0;
}
