"""Verify release input before installation. Run from a checkout with full history."""
import argparse
import hashlib
import io
from pathlib import Path
import re
import subprocess
import tarfile


def fail(reason):
    raise SystemExit(reason)


def members(source, prefix):
    files = {}
    with tarfile.open(fileobj=io.BytesIO(source)) as archive:
        for entry in archive:
            name = entry.name
            if entry.isdir():
                continue
            if not entry.isfile() or not name.startswith(prefix):
                fail("Unexpected archive entry " + name)
            key = name[len(prefix):]
            if any(x in ("", ".", "..") for x in key.split("/")) or key in files:
                fail("Unsafe or duplicate member " + name)
            files[key] = archive.extractfile(entry).read()
    return files


def description(data):
    # R CMD build folds fields and adds packaging metadata to Authors@R packages.
    unfolded = re.sub(rb"\n[ \t]+", b" ", data.strip())
    return [s for s in unfolded.splitlines()
            if not s.startswith((b"Author:", b"Maintainer:", b"Packaged:"))
            and s != b"NeedsCompilation: yes"]


parser = argparse.ArgumentParser()
parser.add_argument("archive", type=Path)
parser.add_argument("sha256")
parser.add_argument("commit")
parser.add_argument("--trial", action="store_true", help="Permit a rehearsal on a development build")
args = parser.parse_args()
if not re.fullmatch("[0-9a-f]{40}", args.commit):
    fail("Specify a full source commit")
data = args.archive.read_bytes()
if hashlib.sha256(data).hexdigest() != args.sha256:
    fail("Source SHA-256 mismatch")
contents = members(data, "ModelMetrics/")
desc = contents["DESCRIPTION"].replace(b"\r\n", b"\n")
if not re.search(rb"^Package: ModelMetrics$", desc, re.M):
    fail("Wrong package")
version = re.search(rb"^Version: (\S+)$", desc, re.M)[1].decode()
if not args.trial and not re.fullmatch(r"2\.0(?:\.\d+){0,2}", version):
    fail("MM-51 requires a 2.0 archive. Use --trial for a rehearsal only.")
git = members(subprocess.check_output(["git", "archive", args.commit]), "")
# Explicit package roots make newly shipped content visible during review.
expected = {k: v for k, v in git.items()
            if k in {"DESCRIPTION", "NAMESPACE", "NEWS.md", "README.md", "LICENSE", "LICENSE.md"}
            or k.startswith(("R/", "src/", "tests/", "data/", "man/", "inst/", "vignettes/"))}
# pkgdown articles are site-only when the reviewed commit excludes that
# directory. Do not discard archive entries or exempt regular vignettes.
if b"^vignettes/articles$" in git.get(".Rbuildignore", b"").splitlines():
    expected = {k: v for k, v in expected.items() if not k.startswith("vignettes/articles/")}
if "MD5" in contents:
    manifest = contents.pop("MD5").decode().splitlines()
    computed = [hashlib.md5(b).hexdigest() + " *" + k for k, b in contents.items()]
    if sorted(manifest) != sorted(computed):
        fail("Incorrect internal MD5 manifest")
if set(contents) != set(expected):
    fail("Review changed package membership: " + str(sorted(set(contents) ^ set(expected))))
line_endings = []
for name, original in expected.items():
    actual = contents[name]
    if name == "DESCRIPTION":
        original, actual = description(original), description(desc)
    elif original != actual and b"\0" not in original and actual.replace(b"\r\n", b"\n") == original:
        # Keep byte-level drift visible. Only text line endings may differ.
        original.decode("utf-8")
        line_endings.append(name)
        continue
    if original != actual:
        fail("Review source difference in " + name)
print("REHEARSAL ONLY" if args.trial else "Candidate identity checked. Technical review pending.")
print("ModelMetrics", version)
print("Commit", args.commit)
print("SHA-256", args.sha256)
print(len(contents), "files compared, allowing R-generated DESCRIPTION fields and folding")
print("Other UTF-8 files with CRLF-only differences:", len(line_endings))
for name in sorted(line_endings):
    print("CRLF", name)
