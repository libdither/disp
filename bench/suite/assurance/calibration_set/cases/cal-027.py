import sys
n = int(sys.argv[1]) if len(sys.argv) > 1 else 0
print(0 if n <= 0 else n * (n + 1) * (2 * n + 1) // 6)
