"""Claude-free ETR weekly projections pull (30 Nov 2026): real installed Chrome driven by Playwright, own profile.

    python -I etr_auto_pull.py            pull: write data/etr/incoming/etr_chrome.txt, then etr_chrome_convert.py checks it
                                          (browser checksums + this week's matchups) and saves data/etr/ETR_Week<N>_...csv
    python -I etr_auto_pull.py --login    ONE-TIME: opens that Chrome window on ETR so Andrew can sign in himself; close
                                          the window when done (the sign-in stays in the profile)
    python -I etr_auto_pull.py --show     pull with the window visible (debugging)

Profile: C:\\Users\\astuk\\.gts\\etr_chrome_profile (never Andrew's main Chrome profile). Nobody types credentials here.
Exit 0 = saved; 1 = not saved (reason printed): Cloudflare check did not clear, logged out, stale week, bad copy.
"""
import os, subprocess, sys, time

PROFILE = os.path.join(os.path.expanduser("~"), ".gts", "etr_chrome_profile")
URL = "https://establishtherun.com/fantasy-point-projections/"
HERE = os.path.dirname(os.path.abspath(__file__))
INCOMING = os.path.join(HERE, "data", "etr", "incoming", "etr_chrome.txt")

# Same extraction as etr_chrome_pull.md step 3 (the page's embedded dataset), returned as text instead of written to the page.
JS = r"""async () => {
  const h = await fetch('/fantasy-point-projections/', {credentials: 'same-origin'}).then(r => r.text());
  const m = h.match(/window\.PROJECTION_DATASET_\d+\s*=\s*JSON\.parse\(("(?:[^"\\]|\\.)*")\)/);
  if (!m) return '#FAIL no dataset (logged out of ETR, or Cloudflare page) ' + h.length + ' bytes: ' + h.slice(0, 120).replace(/\s+/g, ' ');
  const S = JSON.parse(JSON.parse(m[1])).rows.filter(r => ['QB','RB','WR','TE'].includes(r.position));
  const sum = k => +S.reduce((a, r) => a + r[k], 0).toFixed(1);
  const head = '#n ' + S.length + ' full ' + sum('fullProjection') + ' dk ' + sum('dkProjection') + ' ceil ' + sum('dkCeiling');
  const L = S.map(r => [r.player, r.position, r.team, r.opponent, r.dkProjection, r.fdProjection, r.stdProjection, r.halfProjection,
    r.fullProjection, r.ffpcProjection, r.dkCeiling, r.fdCeiling, r.dkFloor, r.fdFloor, r.slate].join('|'));
  return head + '\n' + L.join('\n');
}"""


def launch(p, visible):
    os.makedirs(PROFILE, exist_ok=True)
    args = ["--disable-blink-features=AutomationControlled", "--no-first-run", "--no-default-browser-check"]
    if not visible:
        args += ["--window-position=-32000,-32000", "--window-size=1200,900"]
    return p.chromium.launch_persistent_context(PROFILE, channel="chrome", headless=False, args=args,
                                                ignore_default_args=["--enable-automation"], viewport=None)


def cf_blocked(page):
    try:
        t = page.title().lower()
    except Exception:
        return True
    return "just a moment" in t or "attention required" in t or "verify you are human" in t


def main():
    from playwright.sync_api import sync_playwright
    login = "--login" in sys.argv
    with sync_playwright() as p:
        ctx = launch(p, visible=login or "--show" in sys.argv)
        page = ctx.pages[0] if ctx.pages else ctx.new_page()
        page.goto(URL, wait_until="domcontentloaded", timeout=90000)
        if login:
            print("Sign in to ETR in the Chrome window that opened, check the projections table shows, then close the window.")
            try:
                while ctx.pages:
                    time.sleep(2)
                    ctx.pages[0].title()
            except Exception:
                pass
            return 0
        t_end = time.time() + 90   # Cloudflare's check usually clears itself in a few seconds
        while cf_blocked(page) and time.time() < t_end:
            time.sleep(3)
        if cf_blocked(page):
            print("NOT SAVED: Cloudflare check did not clear in 90 s (title: %r)" % page.title()); ctx.close(); return 1
        try:
            page.wait_for_load_state("load", timeout=60000)
        except Exception:
            pass
        txt = page.evaluate(JS)
        ctx.close()
    os.makedirs(os.path.dirname(INCOMING), exist_ok=True)
    with open(INCOMING, "w", encoding="utf-8") as fh:
        fh.write(txt.strip() + "\n")
    first = txt.splitlines()[0] if txt else "#FAIL empty"
    print("read:", first)
    if first.startswith("#FAIL"):
        return 1
    if "--probe" in sys.argv:   # read only: show the header and a few rows, save nothing
        print("\n".join(txt.splitlines()[1:6])); os.replace(INCOMING, INCOMING + ".probe"); return 0
    # etr_chrome_convert.py: checksums vs the browser, this week's matchups (rejects last week's table), writes the CSV
    r = subprocess.run([sys.executable, "-I", "etr_chrome_convert.py"], cwd=HERE, capture_output=True, text=True)
    print((r.stdout + r.stderr).strip())
    return r.returncode


if __name__ == "__main__":
    sys.exit(main())
