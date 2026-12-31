import sys
from collections import Counter
c = Counter(sys.stdin.read())
for k, v in c.items():
    print(f"{k}:{v}")
