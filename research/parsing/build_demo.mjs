// Bundles research/parsing/demo_entry.ts into a single self-contained research/parsing/index.html
import { execFileSync } from "node:child_process"
import { readFileSync, writeFileSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { fileURLToPath } from "node:url"

const here = dirname(fileURLToPath(import.meta.url))
const root = resolve(here, "../..")
const esbuild = resolve(root, "node_modules/.bin/esbuild")

const bundle = execFileSync(
  esbuild,
  [resolve(here, "demo_entry.ts"), "--bundle", "--format=iife", "--target=es2020"],
  { encoding: "utf8" },
)

const tpl = readFileSync(resolve(here, "template.html"), "utf8")
const out = tpl.replace("/*__DEMO_BUNDLE__*/", () => bundle)
writeFileSync(resolve(here, "index.html"), out, "utf8")
console.log(`Built ${resolve(here, "index.html")} (${(out.length / 1024).toFixed(1)} KB)`)
