#!/usr/bin/env python3
"""Read damaged files with HDFor: no crash, no hang, no memory that the file does not justify, no damage unseen.

Usage: fobis build --mode tools-gnu-debug && python3 scripts/fuzz.py [--cases N] [--seed N] [FILE...]
       fobis build --mode tools-gnu-debug && python3 scripts/fuzz.py --as-they-are DIRECTORY...

The files (default: the good ones of src/tests/files) are damaged in turn: bytes changed, a piece zeroed, a piece copied
over another, the end cut. Every other case changes one byte inside a block that has a checksum (scripts/walk.py finds
them), and HDFor must then report an error. hdfor_tool_dump, built with every check of the compiler, reads all the
datasets and attributes of the file that comes out.

With --as-they-are the files of some directories are read unchanged: whatever they hold, HDFor reads or refuses it.

Exit status 1 for a crash, a run above 10 s, memory above 10 times the file and 256 MB, or a change inside a checksummed
block without an error.
"""

from __future__ import annotations

import argparse
import os
import random
import resource
import subprocess
import sys
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import walk

ROOT = Path(__file__).resolve().parent.parent
TOOL = ROOT / "exe-tools-debug" / "hdfor_tool_dump"
SECONDS = 10
MEMORY = 256 << 20
SCRATCH = Path("/dev/shm") if Path("/dev/shm").is_dir() else ROOT / "build"
KNOWN: dict[Path, tuple[bytes, list[tuple[int, int]], int, bool]] = {}


def read(path: Path, size: int) -> tuple[str, str]:
    """Read a file with HDFor; return the outcome (`read`, `refused`, or what went wrong) and its output."""
    raw = SCRATCH / f"hdfor_fuzz.{os.getpid()}.raw"
    limit = MEMORY + 10 * size

    def set_limit() -> None:
        resource.setrlimit(resource.RLIMIT_AS, (limit, limit))
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))

    try:
        run = subprocess.run(
            [os.environ["HDFOR_TOOL"], str(path), str(raw), "attributes"],
            capture_output=True,
            timeout=SECONDS,
            preexec_fn=set_limit,
            check=False,
        )
    except subprocess.TimeoutExpired:
        return "above 10 s", ""
    out = run.stdout.decode("latin-1")
    err = run.stderr.decode("latin-1")
    if "no memory for" in out:
        return "too much memory", out
    if run.returncode not in (0, 1) or "ackward" in err or "Fortran runtime error" in err or "SIG" in err:
        return "crash", err[:600]
    if run.returncode == 1:
        out = "stopped\t" + out  # the whole file refused
    return ("refused" if run.returncode == 1 or "refused\t" in out else "read"), out


def prepare(path: Path) -> tuple[bytes, list[tuple[int, int]], int, bool]:
    """Return the bytes of a file, its checksummed blocks, the refusals of the file as it is and if it stops the tool."""
    if path not in KNOWN:
        walker = walk.Walker(path)
        walker.only_contract = True
        walker.walk()
        blocks = [(address, size) for address, size, *_ in walker.blocks]
        out = read(path, path.stat().st_size)[1]
        KNOWN[path] = (path.read_bytes(), blocks, out.count("refused\t"), out.startswith("stopped\t"))
    return KNOWN[path]


def damage(path: Path, number: int, seed: int) -> tuple[str, str]:
    """Damage a file, read it, and return the outcome and what was done."""
    whole, blocks, refusals, stops = prepare(path)
    rng = random.Random(f"{seed} {path.name} {number}")
    data = bytearray(whole)
    sealed = bool(blocks) and number % 2 == 0
    if sealed:
        address, size = rng.choice(blocks)
        at = address + rng.randrange(size)
        data[at] ^= rng.randrange(1, 256)
        what = f"byte {at}"
    else:
        kind = rng.choice(("bytes", "bytes", "few", "zeros", "copy", "cut"))
        if kind == "cut":
            data = data[: rng.randrange(len(data))]
        elif kind in ("zeros", "copy"):
            size = rng.choice((1, 4, 8, 64, 512, 4096))
            at, source = rng.randrange(len(data)), rng.randrange(len(data))
            piece = bytes(size) if kind == "zeros" else bytes(data[source : source + size])
            data[at : at + len(piece)] = piece
        else:
            for _ in range(rng.randrange(1, 4 if kind == "few" else 40)):
                data[rng.randrange(len(data))] = rng.choice((0, 1, 127, 128, 255, rng.randrange(256)))
        what = kind
    broken = SCRATCH / f"hdfor_fuzz.{os.getpid()}.h5"
    broken.write_bytes(data)
    outcome, out = read(broken, len(whole))
    same = out.count("refused\t") == refusals and out.startswith("stopped\t") == stops and "amaged" not in out
    if sealed and (outcome == "read" or (outcome == "refused" and same)):
        outcome = "damage unseen"
    if outcome == "refused" and same:
        outcome = "read"  # refused is only what is refused in the sound file
    if outcome not in ("read", "refused"):
        kept = ROOT / "build" / f"fuzz_{path.stem}_{number}.h5"
        kept.parent.mkdir(exist_ok=True)
        kept.write_bytes(data)
        what += f", kept as {kept}: {out[:80]!r}"
    return outcome, f"{path.name} {number}: {what}"


def as_is(path: Path) -> tuple[str, str]:
    """Read a file as it is."""
    outcome, out = read(path, path.stat().st_size)
    return outcome, f"{path}: {out[:300]}"


def report(results: list[tuple[str, str]]) -> int:
    """Print the outcomes and return the exit status."""
    outcomes = Counter(r[0] for r in results)
    bad = [(o, w) for o, w in results if o not in ("read", "refused")]
    for outcome, what in bad[:10]:
        print(f"FAIL {outcome}: {what}")
    print(f"fuzz: {len(results)} files, " + ", ".join(f"{n} {o}" for o, n in sorted(outcomes.items())))
    return 1 if bad else 0


def main() -> int:
    """Run the command line."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("paths", nargs="*", type=Path)
    parser.add_argument("--cases", type=int, default=2000)
    parser.add_argument("--jobs", type=int, default=os.cpu_count())
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("--tool", type=Path, default=TOOL, help="hdfor_tool_dump, built by another mode")
    parser.add_argument("--as-they-are", action="store_true", help="read the files of directories unchanged")
    args = parser.parse_args()
    os.environ["HDFOR_TOOL"] = str(args.tool.resolve())
    with ProcessPoolExecutor(args.jobs) as pool:
        if args.as_they_are:
            files = [f for p in args.paths for f in (sorted(p.rglob("*.h5")) if p.is_dir() else [p])]
            return report(list(pool.map(as_is, files, chunksize=4)))
        files = args.paths or sorted((ROOT / "src" / "tests" / "files").glob("*.h5"))
        cases = [(files[i % len(files)], i // len(files)) for i in range(args.cases)]
        results = list(pool.map(damage, *zip(*cases, strict=True), [args.seed] * len(cases), chunksize=16))
    for left in SCRATCH.glob("hdfor_fuzz.*"):
        left.unlink()
    return report(results)


if __name__ == "__main__":
    sys.exit(main())
