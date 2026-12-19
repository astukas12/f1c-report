# ETR weekly projections, read from Andrew's own Chrome (scheduled run; 26 Nov 2026)

Andrew chose this over any automated download: ETR's Cloudflare bot check blocks scripts, so a scheduled Claude run reads
the table from his normal Chrome, where he is signed in to ETR and has passed Cloudflare himself. (The header uses spaces, not = or ;, because the extension hides replies that look like cookie data.)
Read-only: load the
page, read its data, close the tab. Never click anything on ETR, never sign in or out, never change settings.

Do exactly these steps, then stop. Write nothing except the one file in step 4.

1. Call `mcp__claude-in-chrome__list_connected_browsers`. If more than one browser is connected, call
   `mcp__claude-in-chrome__select_browser` with deviceId `4e86b123-1ed0-47f5-8f6f-dc2a18efda83` ("Browser 1" on this computer,
   the one signed in to ETR, 18 Dec 2026). If that browser is not in the list, do not pick another: write the file in step 4
   with the single line `#FAIL the ETR browser is not connected` and stop.
   Then call `mcp__claude-in-chrome__tabs_context_mcp` with `createIfEmpty: true`. If it errors or gets no answer, write the
   file in step 4 with the single line `#FAIL chrome not available` and stop.
2. `navigate` that tab to `https://establishtherun.com/robots.txt` and wait until the tab's url is that address
   (poll `tabs_context_mcp`; up to 60 s).
3. ETR's page can take well over 45 s to load, so start the load in the background first. Run with `javascript_tool`:
   ```js
   window.__etr = null; fetch('/fantasy-point-projections/', {credentials: 'same-origin'}).then(r => r.text())
     .then(t => { window.__etr = t; }, e => { window.__etr = '#ERR ' + e; }); 'started'
   ```
   Then run `window.__etr ? window.__etr.length : 0` with `javascript_tool` every 10 s until it is not 0, for up to
   120 s. If it is still 0 after 120 s, write the file in step 4 with the single line `#FAIL ETR page did not load in 120 s`,
   close the tab and stop. Once it has loaded, run this with `javascript_tool` on that tab:
   ```js
   const h = window.__etr;
   const m = h.match(/window\.PROJECTION_DATASET_\d+\s*=\s*JSON\.parse\(("(?:[^"\\]|\\.)*")\)/);
   const S = m ? JSON.parse(JSON.parse(m[1])).rows.filter(r => ['QB','RB','WR','TE'].includes(r.position)) : [];
   const sum = k => +S.reduce((a, r) => a + r[k], 0).toFixed(1);
   const head = '#n ' + S.length + ' full ' + sum('fullProjection') + ' dk ' + sum('dkProjection') + ' ceil ' + sum('dkCeiling');
   const L = S.map(r => [r.player, r.position, r.team, r.opponent, r.dkProjection, r.fdProjection, r.stdProjection, r.halfProjection,
     r.fullProjection, r.ffpcProjection, r.dkCeiling, r.fdCeiling, r.dkFloor, r.fdFloor, r.slate].join('|'));
   document.body.innerHTML = ''; const pre = document.createElement('pre');
   pre.textContent = m ? 'ETRBEGIN\n' + head + '\n' + L.join('\n') + '\nETREND' : 'ETRBEGIN\n#FAIL no dataset (logged out of ETR?)\nETREND';
   document.body.appendChild(pre); head
   ```
4. Call `get_page_text` on the tab. Take everything between the `ETRBEGIN` and `ETREND` lines (not those two lines) and
   write it, unchanged, to `C:\Users\astuk\OneDrive\Documents\nascaR\Fantasy\F1C_Review\data\etr\incoming\etr_chrome.txt`.
   Copy the lines exactly: every name, number and `|`; do not reformat, sort, round or drop any line.
5. Close the tab with `tabs_close_mcp`. Reply with one line: the `#n ...` header, or the `#FAIL` reason.
