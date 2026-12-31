"""Check and save the ETR table read from Andrew's Chrome (etr_chrome_pull.md) as this week's ETR projections file.

    python etr_chrome_convert.py        (run from F1C_Review; exit 0 = saved, 1 = not saved, reason printed)

Checks before saving: the browser's own checksums (row count and three column totals) match the copied lines exactly, and
the matchups are this NFL week's (ESPN scoreboard), so a stale or mis-copied table never becomes the week's file.
Writes data/etr/ETR_Week<N>_Projections_<MMDD_HHMM>.csv in the same layout as the old automated pull.
"""
import csv, datetime, json, os, sys, time, urllib.request

IN = os.path.join("data", "etr", "incoming", "etr_chrome.txt")
HDR = ["Player", "Pos", "Team", "Opp", "DK Proj", "FD Proj", "Std Proj", "Half PPR Proj", "Full PPR Proj", "FFPC Proj",
       "DK Ceiling", "FD Ceiling", "DK Floor", "FD Floor", "Slate"]
TEAM = {"WSH": "WAS", "LAR": "LA", "JAC": "JAX"}

def fail(msg):
    print("NOT SAVED:", msg); sys.exit(1)

if not os.path.exists(IN) or (datetime.datetime.now().timestamp() - os.path.getmtime(IN)) > 1800:
    fail("no fresh read from Chrome (file missing or over 30 min old)")
lines = [l.strip() for l in open(IN, encoding="utf-8").read().splitlines() if l.strip()]
if not lines or lines[0].startswith("#FAIL"):
    fail(lines[0] if lines else "empty read")
tok = lines[0].lstrip("#").replace("=", " ").replace(";", " ").split(); head = dict(zip(tok[0::2], tok[1::2]))   # "#n 417 full 2651.4 dk .. ceil .."
rows = [l.split("|") for l in lines[1:]]
if any(len(r) != 15 for r in rows): fail("malformed line(s)")
tot = lambda i: round(sum(float(r[i]) for r in rows), 1)
got = {"n": len(rows), "full": tot(8), "dk": tot(4), "ceil": tot(10)}
want = {"n": int(head["n"]), "full": float(head["full"]), "dk": float(head["dk"]), "ceil": float(head["ceil"])}
if got != want: fail(f"copy does not match the browser: got {got}, browser {want}")

def getj(u):
    for k in range(3):  # ESPN/Sleeper sometimes give a one-off 403 or timeout; try 3 times, 15 s apart
        try:
            return json.load(urllib.request.urlopen(urllib.request.Request(u, headers={"User-Agent": "Mozilla/5.0"}), timeout=30))
        except Exception:
            if k == 2: raise
            time.sleep(15)
week = int(getj("https://api.sleeper.app/v1/state/nfl")["week"])
sb = getj(f"https://site.api.espn.com/apis/site/v2/sports/football/nfl/scoreboard?seasontype=2&week={week}&dates=2026")
pairs = set()
for e in sb["events"]:
    t = [TEAM.get(c["team"]["abbreviation"], c["team"]["abbreviation"]) for c in e["competitions"][0]["competitors"]]
    pairs |= {(t[0], t[1]), (t[1], t[0])}
etr = {(TEAM.get(r[2], r[2]), TEAM.get(r[3].lstrip("@"), r[3].lstrip("@"))) for r in rows}
share = len(etr & pairs) / max(1, len(etr))
if share < .8: fail(f"matchups are not week {week}'s ({share:.0%} match)")

stamp = datetime.datetime.now().strftime("%m%d_%H%M")
out = os.path.join("data", "etr", f"ETR_Week{week}_Projections_{stamp}.csv")
with open(out, "w", newline="", encoding="utf-8") as fh:
    w = csv.writer(fh, quoting=csv.QUOTE_NONNUMERIC); w.writerow(HDR)
    for r in rows: w.writerow(r[:4] + [float(x) for x in r[4:14]] + [r[14]])
os.replace(IN, IN + ".done")
print(f"SAVED {out}: {len(rows)} players, week {week}, totals match the browser")
