import sys
data = sys.stdin.read()
lines = data.split('\n')
print('\n'.join(ln[::-1] for ln in lines))
