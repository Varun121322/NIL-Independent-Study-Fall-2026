"""Fetch a Sports-Reference CBB team-season page and print the top N players by total minutes.

usage: python3 -I sr_rotation.py school_slug season_end_year [N]
Prints tab-separated: school, season, rank, player, class, games, minutes
"""
import re, subprocess, sys, time
from html import unescape


def main():
    slug, season = sys.argv[1], sys.argv[2]
    n = int(sys.argv[3]) if len(sys.argv) > 3 else 8
    url = f"https://www.sports-reference.com/cbb/schools/{slug}/men/{season}.html"
    html = subprocess.run(["curl", "-sL", "--compressed", "--max-time", "60", "-A", "Mozilla/5.0", url],
                          capture_output=True).stdout.decode("utf-8", "replace")
    html = html.replace("<!--", "").replace("-->", "")  # some tables are hidden in comments

    classes = {}
    roster = re.search(r'<table[^>]*id="roster".*?</table>', html, re.S)
    if roster:
        for row in re.findall(r"<tr[^>]*>(.*?)</tr>", roster.group(0), re.S):
            name = re.search(r'data-stat="player"[^>]*>(.*?)</t[hd]>', row, re.S)
            cls = re.search(r'data-stat="class"[^>]*>(.*?)</td>', row, re.S)
            if name and cls:
                classes[unescape(re.sub(r"<[^>]+>", "", name.group(1))).strip()] = re.sub(r"<[^>]+>", "", cls.group(1)).strip()

    table = re.search(r'<table[^>]*id="players_totals".*?</table>', html, re.S)
    if not table:
        print(f"{slug}\t{season}\tNO_TOTALS_TABLE", file=sys.stderr)
        sys.exit(1)
    players = []
    for row in re.findall(r"<tr[^>]*>(.*?)</tr>", table.group(0), re.S):
        name = re.search(r'data-stat="(?:player|name_display)"[^>]*>(.*?)</t[hd]>', row, re.S)
        mp = re.search(r'data-stat="mp"[^>]*>([\d,]*)</td>', row)
        g = re.search(r'data-stat="g"[^>]*>(\d*)</td>', row)
        if not (name and mp and mp.group(1)):
            continue
        nm = unescape(re.sub(r"<[^>]+>", "", name.group(1))).strip()
        if nm in ("Team Totals", "Player", ""):
            continue
        players.append((nm, int(mp.group(1).replace(",", "")), g.group(1) if g else ""))
    players.sort(key=lambda p: -p[1])
    for i, (nm, mp, g) in enumerate(players[:n], 1):
        print("\t".join([slug, season, str(i), nm, classes.get(nm, ""), g, str(mp)]))


if __name__ == "__main__":
    main()
