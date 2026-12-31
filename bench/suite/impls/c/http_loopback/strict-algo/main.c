#include <arpa/inet.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <threads.h>
#include <time.h>
#include <unistd.h>

enum { WORKERS = 4 };
typedef struct {
  int client, server, id, n;
  uint64_t sum, *ns;
} Worker;

static uint64_t now_ns(void) {
  struct timespec t;
  if (clock_gettime(CLOCK_MONOTONIC, &t))
    exit(1);
  return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static uint64_t mix(uint64_t x) {
  x += 0x9e3779b97f4a7c15ULL;
  x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ULL;
  x = (x ^ (x >> 27)) * 0x94d049bb133111ebULL;
  return x ^ (x >> 31);
}

static int response(char *buf, int i, uint64_t h) {
  char body[80];
  int n = snprintf(body, sizeof body, "{\"i\":%d,\"h\":%" PRIu64 "}", i, h);
  return snprintf(buf, 256,
                  "HTTP/1.1 200 OK\r\nContent-Type: "
                  "application/json\r\nContent-Length: %d\r\n\r\n%s",
                  n, body);
}

static void send_all(int fd, const char *buf, int n) {
  while (n) {
    ssize_t sent = send(fd, buf, n, 0);
    if (sent <= 0)
      exit(1);
    buf += sent;
    n -= sent;
  }
}

static int serve(void *arg) {
  Worker *w = arg;
  FILE *input = fdopen(w->server, "r");
  if (!input)
    exit(1);
  char line[256], reply[256];
  while (fgets(line, sizeof line, input)) {
    int i;
    char version[16];
    if (sscanf(line, "GET /json?i=%d %15s", &i, version) != 2 ||
        strcmp(version, "HTTP/1.1"))
      exit(1);
    do {
      if (!fgets(line, sizeof line, input))
        exit(1);
    } while (strcmp(line, "\r\n"));
    int len = response(reply, i, mix(i));
    send_all(w->server, reply, len);
  }
  fclose(input);
  return 0;
}

static int client(void *arg) {
  Worker *w = arg;
  char request[128], expected[256], reply[256];
  for (int i = w->id; i < w->n; i += WORKERS) {
    int len = snprintf(request, sizeof request,
                       "GET /json?i=%d HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n", i);
    uint64_t h = mix(i);
    int size = response(expected, i, h);
    uint64_t start = now_ns();
    send_all(w->client, request, len);
    if (recv(w->client, reply, size, MSG_WAITALL) != size ||
        memcmp(reply, expected, size))
      exit(1);
    w->ns[i] = now_ns() - start;
    w->sum += h;
  }
  close(w->client);
  return 0;
}

static int compare(const void *a, const void *b) {
  uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
  return (x > y) - (x < y);
}

static void report(const char *path, uint64_t *ns, size_t n, uint64_t elapsed) {
  qsort(ns, n, sizeof *ns, compare);
  char *tmp = malloc(strlen(path) + 16);
  if (!tmp)
    exit(1);
  sprintf(tmp, "%s.XXXXXX", path);
  int fd = mkstemp(tmp);
  if (fd < 0)
    exit(1);
  FILE *file = fdopen(fd, "w");
  if (!file ||
      fprintf(file,
              "{\"p50_us\":%.3f,\"p95_us\":%.3f,\"p99_us\":%.3f,\"req_per_"
              "sec\":%.3f}\n",
              ns[(50 * n - 1) / 100] / 1000., ns[(95 * n - 1) / 100] / 1000.,
              ns[(99 * n - 1) / 100] / 1000., n * 1e9 / elapsed) < 0 ||
      fclose(file) || rename(tmp, path))
    exit(1);
  free(tmp);
}

int main(int argc, char **argv) {
  int n = argc > 1 ? atoi(argv[1]) : 200;
  if (n <= 0 || n > INT32_MAX - WORKERS)
    return 1;
  uint64_t *ns = calloc(n, sizeof *ns);
  int listener = socket(AF_INET, SOCK_STREAM, 0);
  struct sockaddr_in addr = {.sin_family = AF_INET,
                             .sin_addr = {.s_addr = htonl(INADDR_LOOPBACK)},
                             .sin_port = 0};
  socklen_t len = sizeof addr;
  if (!ns || listener < 0 || bind(listener, (struct sockaddr *)&addr, len) ||
      listen(listener, WORKERS) ||
      getsockname(listener, (struct sockaddr *)&addr, &len))
    return 1;
  Worker workers[WORKERS];
  thrd_t clients[WORKERS], servers[WORKERS];
  for (int i = 0; i < WORKERS; i++) {
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0 || connect(fd, (struct sockaddr *)&addr, len))
      return 1;
    int peer = accept(listener, NULL, NULL);
    if (peer < 0)
      return 1;
    workers[i] = (Worker){fd, peer, i, n, 0, ns};
    if (thrd_create(&servers[i], serve, &workers[i]) != thrd_success)
      return 1;
  }
  close(listener);
  uint64_t start = now_ns(), sum = 0;
  for (int i = 0; i < WORKERS; i++)
    if (thrd_create(&clients[i], client, &workers[i]) != thrd_success)
      return 1;
  for (int i = 0; i < WORKERS; i++) {
    if (thrd_join(clients[i], NULL) != thrd_success)
      return 1;
    sum += workers[i].sum;
  }
  uint64_t elapsed = now_ns() - start;
  for (int i = 0; i < WORKERS; i++)
    if (thrd_join(servers[i], NULL) != thrd_success)
      return 1;
  const char *path = getenv("BENCH_LATENCY_OUT");
  if (path && *path)
    report(path, ns, n, elapsed);
  printf("%d %016" PRIx64 "\n", n, sum);
  free(ns);
  return 0;
}
