#!/usr/bin/env python3
"""Add newly issued All Plan Letters to plans/manifests/dhcs_apl_archive.json.

DHCS answers scripted requests with a bot-protection challenge, so this never
requests dhcs.ca.gov. It reads the Internet Archive's newest capture of the
DHCS All Plan Letters page, finds letters the manifest does not have yet, and
looks up an archived capture of each letter's PDF. Each capture is downloaded
once to confirm it is a whole PDF (%PDF ... %%EOF) and to pin its SHA-256;
nothing is written to data/ — `fetch_all("dhcs_apl")` does the downloading.

A letter whose PDF the archive has not captured is still added, marked
"not archived", with its DHCS link: its supersession links are real and
belong in the graph now, and the fetcher can take its PDF from data/inbox/
if you save it there from your own browser. Each run re-checks those letters,
so a capture made later is picked up.

    python3 scripts/refresh_apl_manifest.py                  # newest capture
    python3 scripts/refresh_apl_manifest.py --page list.html # a saved copy of the page
    python3 scripts/refresh_apl_manifest.py --dry-run        # report only

Standard library only. About one request per second to web.archive.org.
"""

from __future__ import annotations

import argparse
import datetime as dt
import gzip
import hashlib
import html
import json
import re
import time
import urllib.parse
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
MANIFEST = ROOT / "plans" / "manifests" / "dhcs_apl_archive.json"
LIST_PAGE = "https://www.dhcs.ca.gov/forms-laws-publications/managed-care-all-plan-letters-1998-to-current/"
CDX = "https://web.archive.org/cdx/search/cdx"
UA = "lhpc_kb/1.0 (policy knowledge base; 1 req/sec)"
PAUSE = 1.0
_last = 0.0


def get(url: str, retries: int = 4) -> bytes:
    global _last
    for attempt in range(retries):
        wait = PAUSE - (time.monotonic() - _last)
        if wait > 0:
            time.sleep(wait)
        _last = time.monotonic()
        try:
            req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept-Encoding": "gzip"})
            with urllib.request.urlopen(req, timeout=120) as r:
                body = r.read()
            return gzip.decompress(body) if body[:2] == b"\x1f\x8b" else body
        except Exception:
            if attempt == retries - 1:
                raise
            time.sleep(2 * 2 ** attempt)
    raise RuntimeError("unreachable")


def captures(url: str, mimetype: str | None = None) -> list[dict]:
    q = {"url": url.removeprefix("https://"), "output": "json",
         "fl": "timestamp,original,mimetype,length", "filter": "statuscode:200"}
    query = urllib.parse.urlencode(q)
    if mimetype:
        query += "&filter=mimetype:" + urllib.parse.quote(mimetype)
    rows = json.loads(get(f"{CDX}?{query}") or b"[]")
    return [dict(zip(rows[0], r)) for r in rows[1:]] if rows else []


def snapshot(ts: str, original: str) -> str:
    return f"https://web.archive.org/web/{ts}id_/{original}"


def whole_pdf(b: bytes) -> bool:
    return b"%PDF" in b[:1024] and b"%%EOF" in b[-2048:]


def text(fragment: str) -> str:
    return re.sub(r"\s+", " ", html.unescape(re.sub(r"<[^>]+>", " ", fragment))).strip()


def parse_list(page: str) -> list[dict]:
    """Rows of the DHCS table: <td><a href=PDF>APL yy-nnn</a></td><td>title…</td><td>m/d/yyyy</td>."""
    out = []
    for row in re.findall(r"<tr>(.*?)</tr>", page, flags=re.S | re.I):
        cells = re.findall(r"<td[^>]*>(.*?)</td>", row, flags=re.S | re.I)
        if len(cells) < 3:
            continue
        a = re.search(r'<a[^>]+href="([^"]+)"[^>]*>(.*?)</a>', cells[0], flags=re.S | re.I)
        if not a:
            continue
        m = re.match(r"APL\s*(\d{2})-(\d{3})$", text(a.group(2)))
        if not m:
            continue
        # The title cell also lists attachments in a nested list; the title
        # is what precedes it.
        title = text(re.split(r"<(?:div|ul)\b", cells[1], maxsplit=1, flags=re.I)[0])
        try:
            issued = dt.datetime.strptime(text(cells[2]), "%m/%d/%Y").date().isoformat()
        except ValueError:
            issued = ""
        out.append({"id": f"APL {m.group(1)}-{m.group(2)}", "title": title,
                    "issued": issued, "url": a.group(1).rstrip(",")})
    return out


def supersedes(title: str) -> tuple[list[str], list[str]]:
    """APL and Policy Letter ids a title says this letter supersedes.

    "(Supersedes APLs 00-012, 18-022, and Policy Letters 98-006, 98-010)"
    -> (["APL 00-012", "APL 18-022"], ["PL 98-006", "PL 98-010"]). Each number
    takes the series named most recently before it, so the PL numbers are
    never mistaken for APLs with the same digits.
    """
    m = re.search(r"(?i)\bsupersedes\b(.*?)(?:\)|$)", title)
    if not m:
        return [], []
    apl, pl, series = [], [], "APL"
    for tok in re.finditer(r"(?i)(APLs?|Policy\s+Letters?|PLs?)\b|(\d{2})\s*-\s*(\d{3})", m.group(1)):
        if tok.group(1):
            series = "APL" if tok.group(1).upper().startswith("APL") else "PL"
        else:
            (apl if series == "APL" else pl).append(f"{series} {tok.group(2)}-{tok.group(3)}")
    return apl, pl


def safe_mirror(issued: str, lid: str, url: str) -> str:
    return f"{issued[:4] or 'unknown'}/{lid.replace(' ', '')}/{lid.replace(' ', '')}.pdf"


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--page", help="a saved copy of the DHCS list page (HTML), instead of the archive's")
    args = ap.parse_args()

    manifest = json.loads(MANIFEST.read_text())
    have = {d["policy_number"] for d in manifest["documents"] if d.get("archive_url")}
    pending = {d["policy_number"] for d in manifest["documents"] if not d.get("archive_url")}

    if args.page:
        raw = Path(args.page).read_bytes()
        page = (gzip.decompress(raw) if raw[:2] == b"\x1f\x8b" else raw).decode("utf-8", "replace")
        snap = args.page
    else:
        caps = [c for c in captures(LIST_PAGE) if int(c["length"]) > 5000]   # skip challenge pages
        if not caps:
            raise SystemExit("the archive has no usable capture of the DHCS list page")
        latest = max(caps, key=lambda c: c["timestamp"])
        page = get(snapshot(latest["timestamp"], latest["original"])).decode("utf-8", "replace")
        snap = latest["timestamp"]
    if "Incapsula" in page and len(page) < 5000:
        raise SystemExit("that copy of the page is the bot-protection challenge, not the list")
    listed = parse_list(page)
    new = [r for r in listed if r["id"] not in have]
    print(f"list page ({snap}): {len(listed)} letters, {len(new)} without an archived PDF in the manifest")

    added, missing = [], []
    for r in sorted(new, key=lambda r: r["id"]):
        try:
            pdf_caps = sorted(captures(r["url"].split("?")[0]), key=lambda c: c["timestamp"], reverse=True)
        except Exception as e:
            print(f"  ? {r['id']}: archive lookup failed ({e.__class__.__name__}); will re-check next run")
            pdf_caps = []
        got = None
        for c in pdf_caps:
            body = get(snapshot(c["timestamp"], c["original"]))
            if whole_pdf(body):
                got = (c, hashlib.sha256(body).hexdigest(), len(body))
                break
        if not got:
            missing.append(r)
            print(f"  ✗ {r['id']}: no whole PDF captured")
            # Still a letter DHCS lists: add it without a capture, so its
            # supersession links reach the graph and the fetcher can take
            # the PDF from data/inbox/.
            if r["id"] not in pending:
                added.append({"policy_number": r["id"], "title": f"{r['id']}: {r['title']}",
                              "date_published": r["issued"], "doc_kind": "apl",
                              "source_url": r["url"], "archive_url": "", "archive_timestamp": "",
                              "sha256": "", "mirror_path": safe_mirror(r["issued"], r["id"], r["url"]),
                              "status": "not archived"})
            continue
        c, sha, size = got
        title = f"{r['id']}: {r['title']}"
        added.append({"policy_number": r["id"], "title": title, "date_published": r["issued"],
                      "doc_kind": "apl", "source_url": r["url"],
                      "archive_url": snapshot(c["timestamp"], c["original"]),
                      "archive_timestamp": c["timestamp"], "sha256": sha,
                      "mirror_path": safe_mirror(r["issued"], r["id"], r["url"])})
        print(f"  + {r['id']} ({r['issued']}, {size // 1024} KB, captured {c['timestamp'][:8]})")

    # Supersession stated in the new letters' titles, newer -> older.
    issued = {d["policy_number"]: d.get("date_published", "") for d in manifest["documents"] + added}
    known = {(s["newer"], s["older"]) for s in manifest.get("supersession", [])}
    known_other = {(s["newer"], s["older"]) for s in manifest.get("supersession_other_series", [])}
    sup_new, other_new = [], []
    for r in new:
        apls, pls = supersedes(r["title"])
        for older in apls:
            if (r["id"], older) not in known:
                sup_new.append({"newer": r["id"], "older": older, "newer_issued": r["issued"],
                                "older_issued": issued.get(older, ""), "sources": ["list page"]})
        for older in pls:
            if (r["id"], older) not in known_other:
                other_new.append({"newer": r["id"], "older": older, "newer_issued": r["issued"],
                                  "older_issued": "", "sources": ["list page"]})

    print(f"{sum(1 for a in added if a['archive_url'])} letters with archived PDFs, "
          f"{sum(1 for a in added if not a['archive_url'])} listed but not archived, "
          f"{len(sup_new)} supersession links"
          f" (+{len(other_new)} to the PL series)")
    if missing:
        print("Not captured by the archive yet; save from DHCS in your own browser:")
        for r in missing:
            print(f"  {r['id']}  {r['url']}")
    if args.dry_run or not (added or sup_new or other_new):
        return

    # A letter that was pending and now has a capture replaces its entry.
    found = {a["policy_number"] for a in added if a["archive_url"]}
    keep = [d for d in manifest["documents"] if not (d["policy_number"] in found and not d.get("archive_url"))]
    manifest["documents"] = sorted(keep + added,
                                   key=lambda d: (d["date_published"], d["policy_number"]), reverse=True)
    manifest["supersession"] = sorted(manifest.get("supersession", []) + sup_new,
                                      key=lambda s: (s["newer"], s["older"]))
    manifest["supersession_other_series"] = sorted(
        manifest.get("supersession_other_series", []) + other_new, key=lambda s: (s["newer"], s["older"]))
    manifest["refreshed"] = {"list_snapshot": snap if not args.page else "saved page",
                             "on": dt.date.today().isoformat(), "added": len(added)}
    MANIFEST.write_text(json.dumps(manifest, indent=1) + "\n")
    print(f"updated {MANIFEST.relative_to(ROOT)}: {len(manifest['documents'])} letters")


if __name__ == "__main__":
    main()
