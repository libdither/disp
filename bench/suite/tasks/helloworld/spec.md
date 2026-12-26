# Task: `helloworld`

## Contract
- **Arguments**: ignore any CLI arguments.
- **Stdin**: none.
- **Stdout**: write the exact 13 bytes `Hello world!\n` (ASCII, LF newline) and exit 0.

## Track Rules
- `strict-algo` & `idiomatic-safe`: minimal standalone program printing `Hello world!\n`.
- `verified`: checked by the language's formal verifier (`T4`) with no unsafe escapes.
- Measures cold process startup latency, minimal peak RSS, and binary size.
