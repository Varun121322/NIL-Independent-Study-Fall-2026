import subprocess, time, sys, os

RAW = sys.argv[1]
CJ = os.path.join(RAW, "cj.txt")
DATES = {2022: "20220313", 2023: "20230312", 2024: "20240317", 2025: "20250316", 2026: "20260315"}

def get(url, out):
    for attempt in range(3):
        subprocess.run(["curl", "-sL", "--compressed", "-A", "Mozilla/5.0", "-c", CJ, "-b", CJ,
                        "-d", "js_test_submitted=1", url, "-o", out], check=True)
        head = open(out, "rb").read(200)
        time.sleep(2.5)
        if b"Verifying" not in head:
            return
    print("FAILED", url)

for y, d in DATES.items():
    get(f"https://barttorvik.com/trank.php?year={y}&end={d}&json=1", os.path.join(RAW, f"trank_{y}_end{d}.json"))
    get(f"https://barttorvik.com/trank.php?year={y}&json=1", os.path.join(RAW, f"trank_{y}_full.json"))
    get(f"https://barttorvik.com/{y}_team_results.csv", os.path.join(RAW, f"{y}_team_results.csv"))
get("https://barttorvik.com/exp_history.json?new", os.path.join(RAW, "exp_history.json"))
get("https://barttorvik.com/effective_talent.json", os.path.join(RAW, "effective_talent.json"))
