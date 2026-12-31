#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
  int to, weight, next;
} Edge;
typedef struct {
  int head, index, low, active, cursor;
  uint64_t dist;
} Vertex;
typedef struct {
  int id;
  uint64_t d;
} Entry;

static uint64_t draw(void) {
  static uint64_t x = 0x123456789abcdef0ULL;
  x ^= x << 13;
  x ^= x >> 7;
  x ^= x << 17;
  return x;
}

static void tarjan(Vertex *v, const Edge *edges, int n) {
  int *stack = malloc(n * sizeof(int)), *frames = malloc(n * sizeof(int));
  if (!stack || !frames)
    exit(1);
  int count = 0, largest = 0, clock = 0, top = 0, depth = 0;
  for (int root = 0; root < n; root++) {
    if (v[root].index)
      continue;
    frames[depth++] = root;
    while (depth) {
      int u = frames[depth - 1];
      Vertex *cur = &v[u];
      if (!cur->index) {
        cur->low = cur->index = ++clock;
        cur->active = 1;
        stack[top++] = u;
        cur->cursor = cur->head;
      }
      if (cur->cursor) {
        Edge e = edges[cur->cursor];
        cur->cursor = e.next;
        Vertex *w = &v[e.to];
        if (!w->index)
          frames[depth++] = e.to;
        else if (w->active && w->index < cur->low)
          cur->low = w->index;
        continue;
      }
      depth--;
      if (depth) {
        Vertex *parent = &v[frames[depth - 1]];
        if (cur->low < parent->low)
          parent->low = cur->low;
      }
      if (cur->index == cur->low) {
        int start = top;
        do {
          v[stack[--top]].active = 0;
        } while (stack[top] != u);
        if (start - top > largest)
          largest = start - top;
        count++;
      }
    }
  }
  printf("%d %d ", count, largest);
  free(stack);
  free(frames);
}

static void push(Entry *heap, int *size, Entry item) {
  int i = ++*size;
  while (i > 1 && heap[i / 2].d > item.d) {
    heap[i] = heap[i / 2];
    i /= 2;
  }
  heap[i] = item;
}

static Entry pop(Entry *heap, int *size) {
  Entry root = heap[1], last = heap[(*size)--];
  int i = 1;
  while (2 * i <= *size) {
    int child = 2 * i;
    if (child < *size && heap[child + 1].d < heap[child].d)
      child++;
    if (last.d <= heap[child].d)
      break;
    heap[i] = heap[child];
    i = child;
  }
  heap[i] = last;
  return root;
}

static void dijkstra(Vertex *v, const Edge *edges, int n) {
  Entry *heap = malloc((3 * n + 2) * sizeof(Entry));
  if (!heap)
    exit(1);
  int size = 0, reachable = 0;
  uint64_t sum = 0;
  for (int i = 0; i < n; i++)
    v[i].dist = UINT64_MAX;
  v[0].dist = 0;
  push(heap, &size, (Entry){0, 0});
  while (size) {
    Entry cur = pop(heap, &size);
    if (cur.d != v[cur.id].dist)
      continue;
    reachable++;
    sum += cur.d;
    for (int j = v[cur.id].head; j; j = edges[j].next) {
      Edge e = edges[j];
      uint64_t d = cur.d + e.weight;
      if (d < v[e.to].dist) {
        v[e.to].dist = d;
        push(heap, &size, (Entry){e.to, d});
      }
    }
  }
  printf("%d %016" PRIx64 "\n", reachable, sum);
  free(heap);
}
int main(int argc, char **argv) {
  int n = argc > 1 ? atoi(argv[1]) : 2000;
  if (n <= 0 || n > INT32_MAX / 6)
    return 1;
  Vertex *v = calloc(n, sizeof(Vertex));
  Edge *edges = calloc(3 * n + 1, sizeof(Edge));
  if (!v || !edges)
    return 1;
  for (int j = 1; j <= 3 * n; j++) {
    int u = draw() % n;
    int dest = draw() % n;
    int weight = draw() % 1000 + 1;
    edges[j] = (Edge){dest, weight, v[u].head};
    v[u].head = j;
  }
  tarjan(v, edges, n);
  dijkstra(v, edges, n);
  free(v);
  free(edges);
  return 0;
}
