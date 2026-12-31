#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""Release metadata consistency gate for tcmnetpharma (audit 2026-12-31).

Reads the repository WORKTREE (not the built tarball) and checks that every
citation / version surface tells one consistent story before a release tag or
Zenodo upload.  Run locally before tagging, and in CI on every push/PR:

    python tools/check-release-meta.py [--root <repo dir>]

Hard FAILs (exit 1):
  - DESCRIPTION: no Version; no URL / BugReports; placeholder or localhost e-mail
  - CITATION.cff / .zenodo.json: version != DESCRIPTION Version
  - .zenodo.json creators miss Zheng/Yu (or wrong order); license != gpl-3.0-only
  - inst/CITATION: placeholder e-mail (e.g. tcmnp.maintainer@localhost);
    missing software or data concept DOI; missing one of the two authors
  - README.md / inst/pkg-docs/*.txt: missing concept DOI; pointing at
    historical version DOIs (23688903 / 23752260 / 23975011); localhost e-mail
  - any scanned file contains an absolute local path (D:/... or C:\\...)

WARNings (reported, exit code unchanged):
  - CITATION.cff date-released / .zenodo.json publication_date look stale
    (before 2026-12-01 while version >= 0.2.2)
  - .zenodo.json still recommends a tag-less install_github() call
"""
import argparse
import json
import re
import sys
from datetime import date
from pathlib import Path

SOFTWARE_DOI = "10.5281/zenodo.23688902"
DATASET_DOI = "10.5281/zenodo.23681366"
FORBIDDEN_VERSION_DOIS = ["23688903", "23752260", "23975011"]
DOWNLOAD_ONLY_DOI = "23681367"  # allowed only on fetch/download lines of README
PLACEHOLDER_EMAIL = "tcmnp.maintainer@localhost"
ABS_PATH_RE = re.compile(r"(?:[A-Za-z]:[\\/](?:update new R|Users|R/|Tools|tcmnetpharma)|\bD:/update new R\b)")

results = []  # (level, area, message)


def fail(area, msg):
    results.append(("FAIL", area, msg))


def warn(area, msg):
    results.append(("WARN", area, msg))


def ok(area, msg):
    results.append(("ok", area, msg))


def read_text(path: Path):
    return path.read_text(encoding="utf-8", errors="replace")


def check_common_text(name, text, version, required_dois, authors):
    if PLACEHOLDER_EMAIL in text or "@localhost" in text:
        fail(name, "contains placeholder/localhost e-mail")
    for doi in required_dois:
        if doi not in text:
            fail(name, f"missing concept DOI {doi}")
    for bad in FORBIDDEN_VERSION_DOIS:
        if bad in text:
            fail(name, f"points at historical/version record {bad} (use the concept DOI only)")
    if version and version not in text:
        fail(name, f"does not mention the current version {version}")
    if authors:
        for a in authors:
            if a not in text:
                warn(name, f"author surname '{a}' not found in text")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--root", default=str(Path(__file__).resolve().parent.parent))
    args = ap.parse_args()
    root = Path(args.root).resolve()

    desc_path = root / "DESCRIPTION"
    if not desc_path.is_file():
        print("FATAL: DESCRIPTION not found under", root)
        return 2
    desc = read_text(desc_path)
    m = re.search(r"(?m)^Version:\s*(\S+)\s*$", desc)
    version = m.group(1) if m else ""
    if not version:
        fail("DESCRIPTION", "no Version field")
    ok_ = version or "?"

    # ---- DESCRIPTION fields ----
    if not re.search(r"(?m)^URL:\s*\S+", desc):
        fail("DESCRIPTION", "missing URL field")
    if not re.search(r"(?m)^BugReports:\s*\S+", desc):
        fail("DESCRIPTION", "missing BugReports field")
    if PLACEHOLDER_EMAIL in desc or "@localhost" in desc:
        fail("DESCRIPTION", "placeholder/localhost e-mail in Maintainer/Author")

    # ---- CITATION.cff ----
    cff = root / "CITATION.cff"
    if cff.is_file():
        t = read_text(cff)
        if version and not re.search(rf"(?m)^version:\s*['\"]?{re.escape(version)}['\"]?\s*$", t):
            fail("CITATION.cff", f"version does not match DESCRIPTION Version {{{version}}}")
        if SOFTWARE_DOI not in t:
            fail("CITATION.cff", f"missing software concept DOI {SOFTWARE_DOI}")
        for bad in FORBIDDEN_VERSION_DOIS:
            if bad in t:
                fail("CITATION.cff", f"historical/version DOI {bad} present")
        if "Yu" not in t or "Zheng" not in t:
            fail("CITATION.cff", "missing one of the two authors (Zheng / Yu)")
        dm = re.search(r'(?m)^date-released:\s*["\']?(\d{4}-\d{2}-\d{2})', t)
        if dm and version >= "0.2.2" and dm.group(1) < "2026-12-01":
            warn("CITATION.cff", f"date-released {dm.group(1)} predates v{version}; update it to the real release date before tagging")
    else:
        warn("CITATION.cff", "file not found")

    # ---- .zenodo.json ----
    zen = root / ".zenodo.json"
    if zen.is_file():
        try:
            z = json.loads(read_text(zen))
        except Exception as e:  # noqa: BLE001
            fail(".zenodo.json", f"invalid JSON: {e}")
            z = {}
        if z:
            if z.get("version") != version:
                fail(".zenodo.json", f"version {z.get('version')!r} != DESCRIPTION Version {version!r}")
            creators = [c.get("name", "") for c in z.get("creators", []) if isinstance(c, dict)]
            joined = "; ".join(creators)
            if "Zheng" not in joined or "Yu" not in joined or len(creators) != 2:
                fail(".zenodo.json", f"creators must be exactly Zheng + Yu, got {creators}")
            elif not (creators[0].startswith("Zheng") and creators[1].startswith("Yu")):
                fail(".zenodo.json", f"creator order must be Zheng then Yu, got {creators}")
            if str(z.get("license", "")).lower() != "gpl-3.0-only":
                fail(".zenodo.json", f"license {z.get('license')!r} != gpl-3.0-only")
            pdm = str(z.get("publication_date", ""))
            if version >= "0.2.2" and pdm and pdm < "2026-12-01":
                warn(".zenodo.json", f"publication_date {pdm} predates v{version}; update it to the real release date before publishing")
            if "install_github" in z.get("description", "") and "@v" not in z.get("description", ""):
                warn(".zenodo.json", "description recommends install_github() without @tag (installs main, not the released version)")
    else:
        warn(".zenodo.json", "file not found")

    # ---- inst/CITATION ----
    cit = root / "inst" / "CITATION"
    if cit.is_file():
        t = read_text(cit)
        check_common_text("inst/CITATION", t, version, [SOFTWARE_DOI, DATASET_DOI], None)
    else:
        fail("inst/CITATION", "file not found")

    # ---- README.md ----
    rd = root / "README.md"
    if rd.is_file():
        t = read_text(rd)
        check_common_text("README.md", t, None, [SOFTWARE_DOI, DATASET_DOI], None)
        # download endpoint 23681367 is legitimate only on fetch/download lines
        for lineno, line in enumerate(t.splitlines(), 1):
            if DOWNLOAD_ONLY_DOI in line and not any(k in line for k in ("fetch-data", "下载", "download")):
                fail("README.md", f"line {lineno}: version record {DOWNLOAD_ONLY_DOI} outside a download context (use concept DOI for citation)")
    else:
        fail("README.md", "file not found")

    # ---- inst/pkg-docs templates (v0.2.2+) ----
    pkg_docs = root / "inst" / "pkg-docs"
    if pkg_docs.is_dir():
        for f in sorted(pkg_docs.glob("*.txt")):
            t = read_text(f)
            name = f"inst/pkg-docs/{f.name}"
            if f.name == "LICENSE.txt":
                continue
            check_common_text(name, t, version, [SOFTWARE_DOI, DATASET_DOI], ["Zheng", "Yu"])

    # ---- local absolute paths on every scanned citation / metadata file ----
    for rel in ["DESCRIPTION", "CITATION.cff", ".zenodo.json", "inst/CITATION", "README.md"]:
        p = root / rel
        if p.is_file():
            for lineno, line in enumerate(read_text(p).splitlines(), 1):
                if ABS_PATH_RE.search(line):
                    fail(rel, f"line {lineno}: absolute local path leaked: {line.strip()[:80]}")
    if pkg_docs.is_dir():
        for f in pkg_docs.glob("*.txt"):
            for lineno, line in enumerate(read_text(f).splitlines(), 1):
                if ABS_PATH_RE.search(line):
                    fail(f"inst/pkg-docs/{f.name}", f"line {lineno}: absolute local path leaked")

    # ---- report ----
    n_fail = sum(1 for r in results if r[0] == "FAIL")
    n_warn = sum(1 for r in results if r[0] == "WARN")
    print(f"check-release-meta :: root={root} version={ok_}")
    for lvl, area, msg in results:
        if lvl != "ok":
            print(f"  [{lvl}] {area}: {msg}")
    if n_fail == 0 and n_warn == 0:
        print("  all checks passed")
    print(f"RESULT: {n_fail} FAIL, {n_warn} WARN")
    return 1 if n_fail else 0


if __name__ == "__main__":
    sys.exit(main())
