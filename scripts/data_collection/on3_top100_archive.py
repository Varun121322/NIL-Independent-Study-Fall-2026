"""Pull On3's men's college basketball NIL top-100 list from Wayback Machine snapshots,
one snapshot per season (latest capture on or before Selection Sunday; else the first after).

usage: python3 -I on3_top100_archive.py HTML_DIR OUT_CSV [SEASON ...]
(2027 = the latest capture so far of the 2026-27 season, for the pre-registered forecast.)
Only page 1 (top 100) of the rankings is archived. The list mixes enrolled college players
with high-school recruits; `is_enrolled` and `college_slug` let us keep college players only.
"""
import csv, json, os, re, subprocess, sys, time
from datetime import datetime

UA = "Mozilla/5.0 (research; NIL academic project)"
PAGE = "https://www.on3.com/nil/rankings/player/college/basketball/"
SELECTION_SUNDAY = {2022: "20220313", 2023: "20230312", 2024: "20240317", 2025: "20250316", 2026: "20260315", 2027: "20270314"}


def curl(url, timeout=90):
    for attempt in range(3):
        r = subprocess.run(["curl", "-sL", "--compressed", "--max-time", str(timeout), "-A", UA, url], capture_output=True)
        body = r.stdout.decode("utf-8", "replace")
        if r.returncode == 0 and body and "Too Many Requests" not in body:
            return body
        time.sleep(10 * (attempt + 1))
    return ""


def list_snapshots():
    body = curl(f"https://web.archive.org/cdx/search/cdx?url={PAGE}&fl=timestamp,length&filter=statuscode:200")
    return [line.split() for line in body.splitlines() if line.strip()]


def parse(html):
    m = re.search(r'<script id="__NEXT_DATA__"[^>]*>(.*?)</script>', html, re.S)
    if not m:
        return None
    return json.loads(m.group(1))["props"]["pageProps"]["nilRankings"]["list"]


def candidates(snaps, season):
    """Snapshots ordered by preference: latest on/before Selection Sunday, then earliest after (<= 45 days)."""
    sel = datetime.strptime(SELECTION_SUNDAY[season], "%Y%m%d")
    days = lambda ts: (datetime.strptime(ts[:8], "%Y%m%d") - sel).days
    in_season = [s for s in snaps if -150 <= days(s[0]) <= 45]
    before = sorted([s for s in in_season if days(s[0]) <= 0], key=lambda s: s[0], reverse=True)
    after = sorted([s for s in in_season if days(s[0]) > 0], key=lambda s: s[0])
    return before + after


def main():
    html_dir, out_csv = sys.argv[1], sys.argv[2]
    os.makedirs(html_dir, exist_ok=True)
    snaps = list_snapshots()
    rows = []
    seasons = [int(a) for a in sys.argv[3:]] or [y for y in SELECTION_SUNDAY if y < 2027]
    for season in seasons:
        for ts, _ in candidates(snaps, season):
            path = os.path.join(html_dir, f"on3_top100_{ts}.html")
            if not os.path.exists(path):
                with open(path, "w", encoding="utf-8") as f:
                    f.write(curl(f"https://web.archive.org/web/{ts}id_/{PAGE}"))
                time.sleep(3)
            try:
                lst = parse(open(path, encoding="utf-8", errors="replace").read())
            except (json.JSONDecodeError, KeyError):
                lst = None
            if not lst:
                print(f"{season}: snapshot {ts} unusable, trying next", file=sys.stderr)
                continue
            for e in lst:
                p, v, st = e["person"], e.get("valuation") or {}, e["person"].get("status") or {}
                rows.append({
                    "season": season, "snapshot": ts, "selection_sunday": SELECTION_SUNDAY[season],
                    "on3_rank": v.get("rank"), "name": p.get("name"), "slug": p.get("slug"),
                    "college_slug": st.get("committedOrganizationSlug"), "is_enrolled": st.get("isEnrolled"),
                    "is_transfer": st.get("isTransfer"), "class_year": p.get("classYear"),
                    "position": p.get("positionAbbreviation"), "nil_status": v.get("nilStatus"),
                    "valuation": v.get("valuation"), "followers": v.get("followers"),
                    "valuation_updated": datetime.utcfromtimestamp(v["lastUpdated"]).strftime("%Y-%m-%d") if v.get("lastUpdated") else "",
                })
            print(f"{season}: used snapshot {ts} ({len(lst)} players)", file=sys.stderr)
            break
        else:
            print(f"{season}: NO usable snapshot", file=sys.stderr)
    with open(out_csv, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader()
        w.writerows(rows)
    print(f"wrote {len(rows)} rows to {out_csv}", file=sys.stderr)


if __name__ == "__main__":
    main()
