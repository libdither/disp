import sys
data = sys.stdin.read()
if data:
    sys.stdout.write('\n'.join(ln[::-1] for ln in data.splitlines()) + '\n')
