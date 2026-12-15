"""Optional, networked build of the published C/Rust comparison programs."""

import argparse
import hashlib
import html
import json
import os
import re
import shlex
import shutil
import subprocess
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve().parent
GAMES = json.loads((HERE / "games.json").read_text())
UPSTREAM = "https://salsa.debian.org/benchmarksgame-team/benchmarksgame.git"
REV = "40296663ed350d5fe4a6ab5e367bab61cb77c219"
KHASH = (
    "https://raw.githubusercontent.com/attractivechaos/klib/97a0fcb790b43b9e5da8994f4671021fec036f19/khash.h"
)
KHASH_SHA = "4582c7fd4b98f61339ce677bb1daa7a45a53075b112a494a335525c4bda72074"
OPENMP = {"binarytrees", "knucleotide", "mandelbrot", "regexredux", "spectralnorm"}
LIBS = {"binarytrees": "-lapr-1", "pidigits": "-lgmp", "regexredux": "-lpcre2-8"}


def checked(path, data, expected):
    if hashlib.sha256(data).hexdigest() != expected:
        raise ValueError(f"unexpected source for {path.name}")
    path.write_bytes(data)


def fetch(src):
    # Fetch only the pages containing the selected programs. Never run a build
    # from the downloaded tree. Extract the first preformatted block as text.
    repo = src / "upstream"
    git = ["git", "-C", repo]
    if not (repo / ".git").exists():
        subprocess.run(["git", "init", "-q", repo], check=True)
        subprocess.run([*git, "remote", "add", "origin", UPSTREAM], check=True)
    pages = {case[lang]["entry"]: case[lang]["sha256"] for case in GAMES.values() for lang in ("gcc", "rust")}
    if not (repo / "ready").exists():
        subprocess.run([*git, "fetch", "-q", "--depth=1", "--filter=blob:none", "origin", REV], check=True)
        subprocess.run(
            [*git, "checkout", REV, "--", *(f"public/program/{p}.html" for p in pages)], check=True
        )
        (repo / "ready").touch()
    for page, expected in pages.items():
        doc = (repo / "public/program" / f"{page}.html").read_text()
        pre = re.search(r"<pre[^>]*>(.*?)</pre>", doc, re.DOTALL)[1]
        text = html.unescape(re.sub(r"<[^>]+>", "", pre)).strip().replace("\xa0", " ")
        ext = ".rs" if "-rust-" in page else ".c"
        checked(src / (page + ext), (text + "\n").encode(), expected)
    header = src / "khash.h"
    if header.exists():
        data = header.read_bytes()
    else:
        with urllib.request.urlopen(KHASH, timeout=60) as response:
            data = response.read()
    checked(header, data, KHASH_SHA)


def build(out):
    src = out / "src"
    for directory in (src, out / "c", out / "rust"):
        directory.mkdir(parents=True, exist_ok=True)
    fetch(src)
    cc = os.environ.get("CC", "gcc")
    common = ["-O3", "-march=native", "-fomit-frame-pointer", "-std=gnu17", "-I.", "-pthread"]
    common.extend(shlex.split(os.environ.get("CPPFLAGS", "")))
    links = shlex.split(os.environ.get("LDFLAGS", ""))
    manifest = (HERE / "controls.toml").read_text()
    for name, case in GAMES.items():
        flags = ["-fopenmp"] if name in OPENMP else []
        if name == "mandelbrot":
            flags += ["-ffp-contract=off"]
        if name == "binarytrees" and shutil.which("apr-1-config"):
            flags += shlex.split(subprocess.check_output(["apr-1-config", "--includes"], text=True))
        subprocess.run(
            [
                cc,
                *common,
                *flags,
                case["gcc"]["entry"] + ".c",
                "-o",
                out / "c" / name,
                *links,
                LIBS.get(name, "-lm"),
            ],
            check=True,
            cwd=src,
        )
        manifest += f'\n[[bin]]\nname="{name}"\npath="{case["rust"]["entry"]}.rs"\n'
    (src / "Cargo.toml").write_text(manifest)
    shutil.copyfile(HERE / "controls.lock", src / "Cargo.lock")
    env = dict(os.environ, RUSTFLAGS=os.environ.get("RUSTFLAGS", "") + " -C target-cpu=native")
    subprocess.run(
        ["cargo", "build", "--locked", "--release", "--target-dir", out / "target"],
        check=True,
        cwd=src,
        env=env,
    )
    for name in GAMES:
        shutil.copy2(out / "target/release" / name, out / "rust" / name)
    versions = {
        key: subprocess.check_output([exe, "--version"], text=True).splitlines()[0]
        for key, exe in (("c", cc), ("rust", "rustc"))
    }
    (out / "versions.json").write_text(json.dumps(versions, indent=2) + "\n")


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("directory", type=Path, help="external build directory")
    build(cli.parse_args().directory.resolve())
