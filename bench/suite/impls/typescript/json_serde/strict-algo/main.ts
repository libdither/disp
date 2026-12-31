import { argument, run } from "./runner.ts";

type Value = null | boolean | bigint | string | Value[] | Map<string, Value>;

function generate(n: number): string {
  const items: string[] = [];
  for (let i = 0; i < n; i++) {
    const opt = i % 5 === 0 ? "null" : (i * 17 + 3) % 1000;
    const score = (i * 37 + 11) % 10000;
    items.push(`{"id":${i},"active":${i % 2 === 0},"name":"item_${i}",` +
      `"tags":[${i % 7},${(i + 1) % 7},${(i + 2) % 7}],"meta":{"score":${score},"opt":${opt}}}`);
  }
  return `{"items":[${items.join(",")}],"count":${n}}`;
}

// The generated grammar has unescaped ASCII strings and unsigned integers.
function parse(text: string): Value {
  let pos = 0;
  function expect(token: string) {
    if (!text.startsWith(token, pos)) throw new Error("unexpected token");
    pos += token.length;
  }
  function quoted(): string {
    expect('"');
    const start = pos;
    while (pos < text.length && text[pos] !== '"') pos++;
    const result = text.slice(start, pos);
    expect('"');
    return result;
  }
  function value(): Value {
    switch (text[pos]) {
      case '"': return quoted();
      case "t": expect("true"); return true;
      case "f": expect("false"); return false;
      case "n": expect("null"); return null;
      case "[": {
        pos++;
        const array: Value[] = [];
        while (text[pos] !== "]") {
          if (array.length) expect(",");
          array.push(value());
        }
        pos++;
        return array;
      }
      case "{": {
        pos++;
        const object = new Map<string, Value>();
        while (text[pos] !== "}") {
          if (object.size) expect(",");
          const key = quoted();
          expect(":");
          object.set(key, value());
        }
        pos++;
        return object;
      }
      default: {
        const start = pos;
        while (text[pos] >= "0" && text[pos] <= "9") pos++;
        if (pos === start) throw new Error("expected number");
        return BigInt(text.slice(start, pos));
      }
    }
  }
  const root = value();
  if (pos !== text.length) throw new Error("trailing input");
  return root;
}

function serialize(v: Value): string {
  if (typeof v === "string") return `"${v}"`;
  if (Array.isArray(v)) return "[" + v.map(serialize).join(",") + "]";
  if (v instanceof Map) {
    return "{" + Array.from(v, ([k, child]) => `"${k}":${serialize(child)}`).join(",") + "}";
  }
  return String(v);
}

function solve(n: number): string {
  const input = generate(n);
  const root = parse(input);
  let nodes = 0, sum = 0n;
  function walk(v: Value) {
    nodes++;
    if (typeof v === "bigint") sum = BigInt.asUintN(64, sum + v);
    if (v instanceof Map || Array.isArray(v)) v.forEach(walk);
  }
  walk(root);
  const output = serialize(root);
  if (output !== input) throw new Error("roundtrip mismatch");
  let hash = 0xcbf29ce484222325n;
  for (let i = 0; i < output.length; i++) {
    hash = BigInt.asUintN(64, (hash ^ BigInt(output.charCodeAt(i))) * 1099511628211n);
  }
  return `${output.length} ${nodes} ${sum} ${hash.toString(16).padStart(16, "0")}\n`;
}

run(solve, argument(50));
