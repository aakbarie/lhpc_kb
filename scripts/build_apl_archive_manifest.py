#!/usr/bin/env python3
"""Build plans/manifests/dhcs_apl_archive.json from an apl_agent catalog.

DHCS serves its All Plan Letters behind an Incapsula challenge, so the
original dhcs_apl manifest needed a browser session cookie to download
anything — which nobody cloning this repository has. The apl_agent project
(catalog.py) enumerates the same letters from the Internet Archive's copies of
the DHCS list page and records, for each letter, the archive capture that
holds a whole PDF and the SHA-256 of those bytes.

This turns that catalog into a manifest the `archive` fetcher
(R/fetch_archive.R) reads. The manifest is committed, so a fresh clone can
fetch every letter from web.archive.org with no cookie and no browser, and
check each download against the SHA-256 of a copy known to be whole.

Only main letters are included (not attachments or superseded revisions of
the same letter), matching what the cookie-based manifest carried.

Usage:
    python3 scripts/build_apl_archive_manifest.py <apl_agent>/v2/data/catalog.json
"""

from __future__ import annotations

import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
OUT = ROOT / "plans" / "manifests" / "dhcs_apl_archive.json"


def snapshot(timestamp: str, original: str) -> str:
    # The id_ form returns the bytes as DHCS served them, without archive markup.
    return f"https://web.archive.org/web/{timestamp}id_/{original}"


def main() -> None:
    if len(sys.argv) < 2:
        sys.exit(__doc__)
    cat = json.loads(Path(sys.argv[1]).read_text())

    docs, skipped = [], []
    for rec in cat["letters"]:
        letter = next((d for d in rec["documents"] if d["role"] == "letter"), None)
        if not letter or not letter.get("archive") or not letter.get("dhcs_url"):
            skipped.append(rec["id"])
            continue
        original = letter["dhcs_url"].split("?")[0]
        local = letter.get("local") or {}
        # Prefer the capture apl_agent verified as a whole PDF. The newest
        # capture is sometimes cut off at 1 MiB, and apl_agent then fell back
        # to an older whole one; that is the one worth pointing at.
        #
        # The pin is the SHA-256 of the bytes apl_agent kept, not the
        # archive's own SHA-1: the CDX digest disagrees with the served bytes
        # for about one capture in six (84 of 459 here), so it cannot be a
        # gate, while the kept file is known to be a whole PDF.
        if local.get("source") == "archive" and not local.get("incomplete"):
            ts, sha256 = local["archive_timestamp"], local.get("sha256", "")
        else:
            ts, sha256 = letter["archive"]["timestamp"], ""
        number = rec["id"]                                  # "APL 26-002"
        docs.append({
            "policy_number": number,
            # The raw title keeps "(Supersedes APL 22-006)": R/graph.R reads
            # supersession out of DHCS's titles, so dropping it would delete
            # those edges.
            "title": f"{number}: {rec.get('title_raw') or rec.get('title') or ''}".strip(),
            "date_published": rec.get("issued") or "",
            "doc_kind": "apl",
            "source_url": original,
            "archive_url": snapshot(ts, original),
            "archive_timestamp": ts,
            "sha256": sha256,
            # Where apl_agent keeps the same file, for KB_APL_MIRROR.
            "mirror_path": local.get("path", "").removeprefix("pdfs/"),
        })

    docs.sort(key=lambda d: (d["date_published"], d["policy_number"]), reverse=True)
    supersession, other_series = declared_supersession(cat)
    src = cat.get("sources", {})
    manifest = {
        "source_page": src.get("list_page", {}).get("url", ""),
        "list_snapshot": src.get("list_page", {}).get("archive_snapshot", ""),
        "harvested": (src.get("archive_pdfs", {}).get("queried") or "")[:10],
        "method": (
            "Internet Archive (Wayback Machine) captures of the DHCS PDFs, enumerated by "
            "apl_agent catalog.py from the archived All Plan Letters page. No request goes "
            "to dhcs.ca.gov. sha256 pins the exact bytes of a capture verified as a whole PDF."
        ),
        "documents": docs,
        "supersession": supersession,
        # Links to the older Policy Letter (PL) series. Recorded, never graphed
        # as APLs: "PL 10-013" and "APL 10-013" are different letters, and
        # minting apl:10-013 for the first would mark the second superseded.
        "supersession_other_series": other_series,
    }
    OUT.write_text(json.dumps(manifest, indent=1) + "\n")
    print(f"wrote {OUT.relative_to(ROOT)}: {len(docs)} letters"
          + (f" ({len(skipped)} skipped: no archived letter PDF)" if skipped else "")
          + f", {len(supersession)} supersession links"
          + f" (+{len(other_series)} to the PL series, not graphed)")


APL_ID = re.compile(r"^APL \d{2}-\d{3}$")


def declared_supersession(cat: dict) -> tuple[list, list]:
    """Every supersession link apl_agent states, as newer -> older pairs.

    apl_agent reads supersession from two places, DHCS's list page and each
    letter's own SUPERSEDES line, and stores it on both ends: A.supersedes
    lists B and B.superseded_by lists A. Both ends are read here, so a link
    stated on only one letter is not lost, and the sources recorded on
    either end are merged.
    """
    letters = {r["id"]: r for r in cat["letters"]}
    pairs: dict[tuple[str, str], set] = {}

    def add(newer: str, older: str) -> None:
        if newer == older:
            return
        srcs = pairs.setdefault((newer, older), set())
        for a, b in ((newer, older), (older, newer)):
            srcs.update((letters.get(a, {}).get("supersession_sources") or {}).get(b, []))

    for r in cat["letters"]:
        for older in r.get("supersedes") or []:
            add(r["id"], older)
        for newer in r.get("superseded_by") or []:
            add(newer, r["id"])

    apl, other = [], []
    for (newer, older), srcs in sorted(pairs.items()):
        row = {"newer": newer, "older": older,
               "newer_issued": letters.get(newer, {}).get("issued") or "",
               "older_issued": letters.get(older, {}).get("issued") or "",
               "sources": sorted(srcs) or ["apl_agent catalog"]}
        (apl if APL_ID.match(newer) and APL_ID.match(older) else other).append(row)
    return apl, other


if __name__ == "__main__":
    main()
