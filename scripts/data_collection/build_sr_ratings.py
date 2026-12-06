"""Parse Sports-Reference season ratings pages (one per season, all D1 teams) into one CSV.
usage: python3 -I build_sr_ratings.py HTML_DIR OUT_CSV
HTML_DIR holds r{YEAR}.html saved from https://www.sports-reference.com/cbb/seasons/men/{YEAR}-ratings.html
SRS = Simple Rating System: points per game better than an average D1 team, adjusted for schedule.
"""
import csv, html, os, re, sys
D, OUT = sys.argv[1], sys.argv[2]
cell = lambda stat, row: (re.search(r'data-stat="%s"[^>]*>(.*?)</td>' % stat, row, re.S) or [None, ""])[1]
strip = lambda x: html.unescape(re.sub(r"<[^>]+>", "", x)).strip()
rows = []
for fn in sorted(os.listdir(D)):
    m = re.fullmatch(r"r(\d{4})\.html", fn)
    if not m:
        continue
    y = int(m.group(1))
    page = open(os.path.join(D, fn), encoding="utf-8").read()
    body = page.split('id="ratings"')[1] if 'id="ratings"' in page else page
    for tr in re.findall(r"<tr >(.*?)</tr>", body, re.S):
        sm = re.search(r'href="/cbb/schools/([^/]+)/men/\d+\.html">([^<]+)</a>', tr)
        if not sm:
            continue
        rows.append(dict(season=y, sr_slug=sm.group(1), school=html.unescape(sm.group(2)), conf=strip(cell("conf_abbr", tr)),
                         wins=strip(cell("wins", tr)), losses=strip(cell("losses", tr)), srs=strip(cell("srs", tr)),
                         sos=strip(cell("sos", tr)), net_rtg=strip(cell("net_rtg", tr))))
with open(OUT, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=list(rows[0])); w.writeheader(); w.writerows(rows)
from collections import Counter
print(Counter(r["season"] for r in rows))
