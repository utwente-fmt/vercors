#!/usr/bin/env python3
"""Compare a sample of this directory with the original of NVIDIA, in a diff tool.

  compare.py vectorAdd           our file next to the original
  compare.py --code vectorAdd    the same, without the VerCors annotations
  compare.py --list              all names, with their original files

The tool is VS Code if it is installed, and otherwise the diff of git, in the terminal. Another
tool: compare.py --tool meld vectorAdd. When a file of ours comes from several original files,
these are put one after the other. The originals are downloaded once, to ~/.cache.
"""
import argparse, os, re, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.realpath(__file__))
REPO = "https://github.com/NVIDIA/cuda-samples.git"
COMMIT = "0ec046d5e99d7214cc8e9fbac2cc1e66f3019878"  # the version that our files are based on

# Annotations, and the lines for the test suite of VerCors. Strings and other comments are
# matched too, so that nothing inside them counts as an annotation.
TOKEN = re.compile(
    r'"(?:\\.|[^"\\\n])*"'
    r"|(?P<ann>/\*[ \t]*@.*?\*/[ \t]*|//[ \t]*@[^\n]*|^//::[^\n]*|^// vercors-only[^\n]*)"
    r"|/\*.*?\*/|//[^\n]*", re.S | re.M)


def pairs():
    """Our file -> (directory in cuda-samples, original files)."""
    result = {}
    with open(os.path.join(HERE, "originals.txt")) as f:
        for line in f:
            if line.strip() and not line.startswith("#"):
                ours, directory, files = line.split(":")
                result[ours] = (directory.strip(), files.split())
    return result


def split_annotations(text):
    """For each line: the line, the line without annotations, and whether it only has annotations."""
    keep = bytearray(b"\1" * len(text))
    for m in TOKEN.finditer(text):
        if m.group("ann") is not None:
            keep[m.start():m.end()] = bytes(m.end() - m.start())
    result, start = [], 0
    for line in text.split("\n"):
        mask = keep[start:start + len(line)]
        code = "".join(c for c, k in zip(line, mask) if k).rstrip()
        # an empty line inside an annotation belongs to it
        inside = start < len(keep) and not keep[start] if not line else 0 in mask
        result.append((line, code, bool(inside) and not code.strip()))
        start += len(line) + 1
    return result


def without_annotations(text):
    return "\n".join(code for _, code, only in split_annotations(text) if not only)


def originals():
    """The directory with NVIDIA's samples. Downloads these if necessary."""
    cache = os.environ.get("XDG_CACHE_HOME") or os.path.expanduser("~/.cache")
    target = os.path.join(cache, "vercors-cuda-samples", COMMIT[:12])
    if not os.path.isdir(target):
        print("Downloading NVIDIA/cuda-samples to", target, file=sys.stderr)
        part = target + ".part"
        shutil.rmtree(part, ignore_errors=True)
        os.makedirs(part)
        for command in (["init", "-q"], ["fetch", "-q", "--depth", "1", REPO, COMMIT],
                        ["checkout", "-q", "FETCH_HEAD"]):
            subprocess.run(["git", "-C", part] + command, check=True)
        os.rename(part, target)
    return target


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("name", nargs="?")
    parser.add_argument("--code", action="store_true", help="leave out the VerCors annotations")
    parser.add_argument("--tool", help="the diff tool, which gets two files")
    parser.add_argument("--list", action="store_true", help="show all names")
    args = parser.parse_args()
    known = pairs()
    if args.list:
        for ours, (directory, files) in known.items():
            print(f"{ours:44} {directory}: {' '.join(files)}")
        return 0
    if not args.name:
        parser.print_help()
        return 2
    name = os.path.basename(args.name)
    name = next((n for n in (name, name + ".cu", name + ".cuh") if n in known), None)
    if name is None:
        print(f"There is no sample {args.name}. See compare.py --list", file=sys.stderr)
        return 2

    directory, files = known[name]
    base = os.path.join(originals(), directory)
    temp = tempfile.mkdtemp(prefix="compare-")
    if len(files) == 1:
        left = os.path.join(base, files[0])
    else:
        left = os.path.join(temp, "original_" + name)
        with open(left, "w") as out:
            for f in files:
                with open(os.path.join(base, f), errors="replace") as original:
                    out.write(f"// ======== {directory}/{f} ========\n{original.read()}\n")
    right = os.path.join(HERE, name)
    if args.code:
        with open(right) as f:
            text = without_annotations(f.read())
        right = os.path.join(temp, "code_" + name)
        with open(right, "w") as out:
            out.write(text)

    if args.tool:
        command = args.tool.split() + [left, right]
    elif shutil.which("code"):
        command = ["code", "--diff", left, right]
    else:
        command = ["git", "diff", "--no-index", "-w", left, right]
    subprocess.run(command)
    return 0


if __name__ == "__main__":
    sys.exit(main())
