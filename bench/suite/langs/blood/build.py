"""Stage a Blood package and keep both compiler stores local to the build."""
import os
from pathlib import Path
import sys

build = Path(sys.argv[1]).resolve()
options, sources = sys.argv[2:], {}
while options and options[-1].endswith(".blood"):
    src = Path(options.pop())
    sources[src.name] = src.read_bytes()

package = build / "package"
package.mkdir(parents=True, exist_ok=True)
sources["package.blood"] = b'Package { name: "bench", version: "0.1.0", entry: "bench.main" }\n'
for old in package.glob("*.blood"):
    if old.name not in sources:
        old.unlink()
for name, content in sources.items():
    dest = package / name
    if not dest.exists() or dest.read_bytes() != content:
        dest.write_bytes(content)

os.chdir(package)
os.environ["XDG_CACHE_HOME"] = str(build / "cache")
os.execvp("blood", ["blood", "--db", str(build / "blood-db"), *options])
