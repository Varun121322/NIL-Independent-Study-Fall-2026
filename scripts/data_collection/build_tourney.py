import re, csv, sys, os, html
D = sys.argv[1]
OUT = sys.argv[2]
YEARS = [int(a) for a in sys.argv[3:]] or list(range(2022, 2027))  # e.g. 2017 2018 2019 2021 (no 2020 tournament)
TEAM = re.compile(r'<div( class="winner")?> <!-- team -->\s*<span>(\d+)</span>\s*<a href="/cbb/schools/([^/]+)/men/\d+\.html">([^<]+)</a>\s*(?:<a href="/cbb/boxscores/[^"]+">(\d+)</a>)?')
FF = re.compile(r"<strong>(\d+)</strong>\s*(<strong>)?<a href='/cbb/schools/([^/]+)/men/\d+\.html'>([^<]+)</a> <a href='/cbb/boxscores/[^']+'>(\d+)</a>")
ROUNDS = ['R64', 'R32', 'S16', 'E8', 'F4', 'Runner-up', 'Champion']
rows = []
for y in YEARS:
    page = open(os.path.join(D, f'{y}.html'), encoding='utf-8').read()
    conf = {}
    rp = open(os.path.join(D, f'r{y}.html'), encoding='utf-8').read()
    for m in re.finditer(r'data-stat="school_name" ><a href="/cbb/schools/([^/]+)/men/\d+\.html">[^<]*</a></td><td class="left " data-stat="conf_abbr"[^>]*><a[^>]*>([^<]+)</a>', rp):
        conf[m.group(1)] = html.unescape(m.group(2))
    secs = re.split(r"<div id='(east|west|south|midwest|national)' class='[^']*'>", page)
    teams = {}
    games = []  # (stage, winner_slug, loser_slug)
    for i in range(1, len(secs), 2):
        reg, body = secs[i], secs[i + 1]
        if reg == 'national':
            body = body.split('id="all_all_tourney"')[0]
        # First Four
        for line in re.findall(r'First Four</strong>(.*?)</p>', body, re.S):
            for g in line.split('<br>'):
                ts = FF.findall(g)
                if len(ts) != 2:
                    continue
                parsed = []
                for seed, strong, slug, name, pts in ts:
                    teams.setdefault(slug, dict(school=html.unescape(name), seed=int(seed), region=reg.capitalize(), ff=True))
                    parsed.append((slug, int(pts)))
                (a, pa), (b, pb) = parsed
                games.append(('FF', a, b) if pa > pb else ('FF', b, a))
        main = re.sub(r'First Four</strong>.*?</p>', '', body, flags=re.S)
        for chunk in main.split('<!-- game -->')[1:]:
            ts = TEAM.findall(chunk)
            ts = [t for t in ts if t[4]]
            if len(ts) != 2:
                continue
            for win, seed, slug, name, pts in ts:
                if reg != 'national':
                    teams.setdefault(slug, dict(school=html.unescape(name), seed=int(seed), region=reg.capitalize(), ff=False))
            (wa, _, a, _, pa), (wb, _, b, _, pb) = ts
            pa, pb = int(pa), int(pb)
            assert (pa > pb) == bool(wa) and (pb > pa) == bool(wb), (y, a, b)
            games.append(('M', a, b) if pa > pb else ('M', b, a))
    wins = {s: 0 for s in teams}
    elim = {}
    for _, w, l in games:
        wins[w] += 1
        elim[l] = w
    for s, t in teams.items():
        mw = wins[s] - 1 if (t['ff'] and wins[s] > 0) else wins[s]
        if t['ff'] and wins[s] == 0:
            rr = 'First Four'
        else:
            rr = ROUNDS[min(mw, 6)]
        if rr == 'Runner-up' and s not in elim:
            rr = '??'
        rows.append(dict(season=y, school=t['school'], sr_slug=s, seed=t['seed'], region=t['region'],
                         first_four='TRUE' if t['ff'] else 'FALSE', wins=wins[s], round_reached=rr,
                         eliminated_by=teams[elim[s]]['school'] if s in elim else '',
                         conference=conf.get(s, '')))
    n = len(teams); tw = sum(wins.values())
    champs = [teams[s]['school'] for s in teams if s not in elim]
    print(y, 'teams', n, 'games', len(games), 'total_wins', tw, 'champ', champs,
          'FF', sum(t['ff'] for t in teams.values()), 'noconf', [s for s in teams if s not in conf])
ORDER = {r: i for i, r in enumerate(['First Four'] + ROUNDS)}
rows.sort(key=lambda r: (r['season'], -ORDER[r['round_reached']], r['seed'], r['school']))
os.makedirs(os.path.dirname(OUT), exist_ok=True)
with open(OUT, 'w', newline='') as f:
    w = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
    w.writeheader(); w.writerows(rows)
from collections import Counter
for y in YEARS:
    print(y, Counter(r['round_reached'] for r in rows if r['season'] == y))
