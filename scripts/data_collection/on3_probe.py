"""Look up archived On3 player pages and report the NIL valuation closest to a target date.

usage: python3 -I on3_probe.py OUTDIR "Player Name" YYYYMMDD [slug_hint]
Prints one tab-separated line: name, target, snapshot, slug, status, valuation, rosterValue, followers, lastUpdated
"""
import json, os, re, subprocess, sys, time, urllib.parse
from datetime import datetime, timezone

UA = "Mozilla/5.0 (research; NIL coverage test)"


def curl(url, out=None, timeout=60):
    cmd = ["curl", "-sL", "--compressed", "--max-time", str(timeout), "-A", UA, url]
    for attempt in range(3):
        r = subprocess.run(cmd, capture_output=True)
        body = r.stdout.decode("utf-8", "replace")
        if r.returncode == 0 and "Temporarily Offline" not in body and "Too Many Requests" not in body:
            return body
        time.sleep(10 * (attempt + 1))
    return ""


def snapshots(slug_prefix):
    q = urllib.parse.quote(f"on3.com/db/{slug_prefix}*", safe="/*")
    body = curl(f"https://web.archive.org/cdx/search/cdx?url={q}&fl=timestamp,original&filter=statuscode:200&limit=500")
    rows = []
    for line in body.splitlines():
        parts = line.split()
        if len(parts) != 2:
            continue
        ts, orig = parts
        m = re.match(r"https?://(?:www\.)?on3\.com/db/([a-z0-9-]+-\d+)/(nil/)?$", orig)
        if m:
            rows.append((ts, m.group(1), orig))
    return rows


def nil_from_page(html):
    m = re.search(r'<script id="__NEXT_DATA__"[^>]*>(.*?)</script>', html, re.S)
    if not m:
        return None
    pp = json.loads(m.group(1)).get("props", {}).get("pageProps", {})
    nv = pp.get("nilValuation") or {}
    return nv


def main():
    outdir, name, target = sys.argv[1], sys.argv[2], sys.argv[3]
    prefix = sys.argv[4] if len(sys.argv) > 4 else re.sub(r"[^a-z0-9]+", "-", name.lower().replace("'", "").replace(".", "")).strip("-")
    rows = snapshots(prefix)
    slugs = sorted({r[1] for r in rows})
    if not rows:
        print("\t".join([name, target, "", prefix, "NO_SNAPSHOT", "", "", "", ""]))
        return
    # closest snapshot to target date
    tgt = datetime.strptime(target, "%Y%m%d")
    rows.sort(key=lambda r: abs((datetime.strptime(r[0][:8], "%Y%m%d") - tgt).days))
    tried = 0
    for ts, slug, orig in rows[:3]:
        tried += 1
        html = curl(f"https://web.archive.org/web/{ts}/{orig}")
        nv = nil_from_page(html) if html else None
        if nv is None:
            continue
        lu = nv.get("lastUpdated")
        lu = datetime.fromtimestamp(lu, timezone.utc).strftime("%Y-%m-%d") if lu else ""
        status = nv.get("nilStatus") or ("Public" if nv.get("valuation") else "None")
        flag = "" if len(slugs) == 1 else f" (slugs:{','.join(slugs)})"
        print("\t".join(str(x) for x in [name, target, ts, slug + flag, status, nv.get("valuation") or "", nv.get("rosterValue") or "", nv.get("followers") or "", lu]))
        return
    print("\t".join([name, target, rows[0][0], rows[0][1], "FETCH_FAILED", "", "", "", ""]))


if __name__ == "__main__":
    main()
