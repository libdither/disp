// Only the byte operations used by the suite's ASCII and binary workloads.
globalThis.Buffer = class Buffer extends Uint8Array {
  static alloc(n) { return new Buffer(n); }
  static allocUnsafe(n) { return new Buffer(n); }
  static from(text) { return super.from(text, ch => ch.charCodeAt(0)); }

  static concat(parts) {
    const out = new Buffer(parts.reduce((len, part) => len + part.length, 0));
    let offset = 0;
    for (const part of parts) {
      out.set(part, offset);
      offset += part.length;
    }
    return out;
  }

  copy(dest, offset, start, end) {
    dest.set(this.subarray(start, end), offset);
  }

  toString(encoding, start, end) {
    return String.fromCharCode(...this.subarray(start, end));
  }
};

globalThis.process = {
  argv: ["qjs", ...scriptArgs],
  env: { BENCH_ITERS: std.getenv("BENCH_ITERS") },
  hrtime: { bigint: () => BigInt(Math.floor(os.now() * 1e6)) },
  stderr: { write: text => std.err.puts(text) },
  stdout: {
    write(data) {
      if (typeof data === "string") std.out.puts(data);
      else std.out.write(data.buffer, data.byteOffset, data.byteLength);
    },
  },
};
