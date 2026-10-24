import json, csv, sys, os, re, html as H

def parse_html(fn):
    out = {}
    h = open(fn, encoding="utf-8", errors="replace").read()
    for chunk in h.split('<tr id="_')[1:]:
        chunk = chunk.split("</tr>")[0]
        m = re.search(r'href="team.php\?team=[^"]*"[^>]*>([^<]+)<', chunk)
        c = re.search(r'conf.php\?conf=([^&"]+)', chunk)
        w = re.search(r'class="34[^"]*"\s*>([+\-]?[0-9.]+)', chunk)
        if m:
            out[H.unescape(m.group(1)).strip()] = (H.unescape(c.group(1)) if c else "", float(w.group(1)) if w else None)
    return out


RAW, OUT = sys.argv[1], sys.argv[2]
DATES = {2022: "2022-03-13", 2023: "2023-03-12", 2024: "2024-03-17", 2025: "2025-03-16", 2026: "2026-03-15"}
exp = json.load(open(os.path.join(RAW, "exp_history.json")))
tal = json.load(open(os.path.join(RAW, "effective_talent.json")))

rows = []
for y, d in DATES.items():
    data = json.load(open(os.path.join(RAW, f"trank_{y}_end{d.replace('-', '')}.json")))
    full = {r[0]: r for r in json.load(open(os.path.join(RAW, f"trank_{y}_full.json")))}
    conf = {r["team"]: r["conf"] for r in csv.DictReader(open(os.path.join(RAW, f"{y}_team_results.csv")))}
    hp = parse_html(os.path.join(RAW, f"trank_{y}_end{d.replace('-', '')}.html"))
    print(y, "html rows", len(hp), "not in json", [t for t in hp if t not in {r[0] for r in data}][:5])
    data = [r for r in data if r[6] and r[6] > 0]
    data.sort(key=lambda r: -float(r[3]))
    ey, ty = exp.get(str(y), {}), tal.get(str(y), {})
    nmiss = 0
    for i, r in enumerate(data, 1):
        team = r[0]
        if team not in conf: nmiss += 1
        e = ey.get(team); t = ty.get(team)
        rows.append(dict(
            season=y, team=team, conference=hp[team][0] if team in hp else conf.get(team, ""), rank=i,
            adj_oe=round(float(r[1]), 3), adj_de=round(float(r[2]), 3), barthag=round(float(r[3]), 5),
            adj_tempo=round(float(r[26]), 2), wins=int(r[5]), losses=int(r[6]) - int(r[5]),
            wab=hp[team][1] if team in hp and hp[team][1] is not None else "",
            experience=round(e, 3) if isinstance(e, (int, float)) else "",
            talent=round(t, 3) if isinstance(t, (int, float)) else "",
            games_full_season=int(full[team][6]) if team in full else "",
            rating_cutoff_date=d, pretourney="TRUE"))
    print(y, "teams", len(data), "missing conf", nmiss,
          "missing html", sum(1 for r in data if r[0] not in hp), "conf mismatch vs static", sum(1 for r in data if r[0] in hp and hp[r[0]][0] != conf.get(r[0])), "missing exp", sum(1 for x in rows if x["season"] == y and x["experience"] == ""))

os.makedirs(os.path.dirname(OUT), exist_ok=True)
with open(OUT, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
    w.writeheader(); w.writerows(rows)
