import 'dart:io';

const int leafSalt = 0x9e3779b97f4a7c15;
const int nodeSalt = 0xd1b54a32d192ed03;

int mix64(int x) {
  x = (x ^ (x >>> 30)) * 0xbf58476d1ce4e5b9;
  x = (x ^ (x >>> 27)) * 0x94d049bb133111eb;
  return x ^ (x >>> 31);
}

int nodeHash(int lh, int rh) {
  final rot = (rh << 17) | (rh >>> 47);
  return mix64(lh ^ rot ^ nodeSalt);
}

final class MerkleNode {
  final int hash;
  final MerkleNode? left;
  final MerkleNode? right;
  const MerkleNode(this.hash, this.left, this.right);
}

MerkleNode buildTree(int depth, int idx) {
  if (depth == 0) {
    return MerkleNode(mix64(idx ^ leafSalt), null, null);
  }
  final left = buildTree(depth - 1, idx << 1);
  final right = buildTree(depth - 1, (idx << 1) | 1);
  return MerkleNode(nodeHash(left.hash, right.hash), left, right);
}

int verifyTree(MerkleNode node) {
  final l = node.left;
  final r = node.right;
  if (l == null || r == null) return 1;
  final lc = verifyTree(l);
  final rc = verifyTree(r);
  if (lc == 0 || rc == 0 || node.hash != nodeHash(l.hash, r.hash)) return 0;
  return 1 + lc + rc;
}

String hex64(int v) {
  final hi = (v >>> 32).toRadixString(16).padLeft(8, '0');
  final lo = (v & 0xffffffff).toRadixString(16).padLeft(8, '0');
  return '$hi$lo';
}

String solve(int depth) {
  final root = buildTree(depth, 0);
  final verified = verifyTree(root);
  return '${hex64(root.hash)} $verified\n';
}

void main(List<String> args) {
  final d = (args.isNotEmpty && args[0].trim().isNotEmpty)
      ? (int.tryParse(args[0].trim()) ?? 10)
      : 10;
  final raw = Platform.environment['BENCH_ITERS'] ?? '';
  final iters = int.tryParse(raw) ?? 0;
  if (iters > 0) {
    final sw = Stopwatch();
    final freq = sw.frequency;
    String out = '';
    for (int i = 0; i < iters; i++) {
      sw.reset();
      sw.start();
      out = solve(d);
      sw.stop();
      final ns = (sw.elapsedTicks * 1000000000) ~/ freq;
      stderr.writeln('ITER_NS ${ns > 0 ? ns : 1}');
    }
    stdout.write(out);
  } else {
    stdout.write(solve(d));
  }
}
