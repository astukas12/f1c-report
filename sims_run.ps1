# F1C weekly sims on a schedule, no Claude involved (Andrew approved 30 Nov 2026: "Build, Rotowire + try ETR auto").
# Tasks "F1C sims Tue 9 PM", "F1C sims Wed 12:15 PM", "F1C sims Wed 9 PM" run this (via GTS\Common\tasks\F1C_Sims_Run.cmd).
#   powershell -File sims_run.ps1 [-TryEtr] [-- extra auto_sims.R args, e.g. --week 13 --no-push]
# 1. Waits for any live_refresh.R run holding logs\live_refresh_preview.lock (live PID, < 90 min old): up to 30 min, then skips.
# 2. Holds that same lock itself, so a live refresh can't start a second sim while this one runs.
# 3. -TryEtr: tries the Claude-free ETR pull (etr_auto_pull.py) first; a saved file for this week is used by auto_sims.R.
# 4. Rscript auto_sims.R (ETR only; no Rotowire since 3 Dec 2026), 60-min cap (killed + logged on timeout).
#    auto_sims.R -> make_preview.R pushes f1c-live, then auto_sims.R renders and pushes the Sim Center: one sim, both pages.
# Full log: logs\sims_run_<yyyyMMdd_HHmm>.log; one summary line per run: logs\sims_run.log
param([switch]$TryEtr, [Parameter(ValueFromRemainingArguments = $true)][string[]]$RArgs)
$ErrorActionPreference = "Continue"
$env:HOME = "C:\Users\astuk"
$F1C = "C:\Users\astuk\OneDrive\Documents\nascaR\Fantasy\F1C_Review"
Set-Location $F1C
New-Item -ItemType Directory -Force logs | Out-Null
$R       = "C:\Program Files\R\R-4.6.1\bin\Rscript.exe"
$LOCK    = "logs\live_refresh_preview.lock"
$stamp   = Get-Date -Format "yyyyMMdd_HHmm"
$log     = "logs\sims_run_$stamp.log"
$summary = "logs\sims_run.log"
$RArgs   = @($RArgs | Where-Object { $_ -and $_ -ne "--" })
function Log($m) { "$(Get-Date -Format 'yyyy-MM-dd HH:mm:ss')  $m" | Out-File $log -Append -Encoding utf8 }
function Summary($code, $result, $src) {
  "$(Get-Date -Format 'yyyy-MM-dd HH:mm')  exit $code  $result  [$src]  ($log)" | Out-File $summary -Append -Encoding utf8
}
function LockHolder {   # PID of a live run holding the lock (< 90 min old), else $null
  if (-not (Test-Path $LOCK)) { return $null }
  $age = ((Get-Date) - (Get-Item $LOCK).LastWriteTime).TotalMinutes
  $lockPid = (Get-Content $LOCK -TotalCount 1 -ErrorAction SilentlyContinue)
  if ($age -ge 90 -or -not $lockPid -or $lockPid -notmatch '^\d+$') { return $null }
  if ([int]$lockPid -eq $PID) { return $null }
  if (Get-Process -Id ([int]$lockPid) -ErrorAction SilentlyContinue) { return $lockPid }
  return $null
}

Log "start: args $($RArgs -join ' ')$(if ($TryEtr) { ' (+ ETR auto pull)' })"
# ---- 1. wait for a running live refresh (up to 30 min) ----
$waitUntil = (Get-Date).AddMinutes(30)
while ($h = LockHolder) {
  if ((Get-Date) -gt $waitUntil) {
    Log "lock still held by pid $h after 30 min: skipped"
    Summary "skip" "RESULT: skipped, live_refresh run (pid $h) still holding the lock" "-"; exit 0
  }
  Log "lock held by pid $h, waiting"; Start-Sleep -Seconds 60
}
# ---- 2. take the lock ----
"$PID" | Set-Content $LOCK -Encoding ascii
try {
  # ---- 3. optional Claude-free ETR pull ----
  if ($TryEtr -and (Test-Path "etr_auto_pull.py")) {
    Log "ETR auto pull"
    $e = Start-Process -FilePath "python" -ArgumentList @("-I", "etr_auto_pull.py") -WorkingDirectory $F1C -NoNewWindow -PassThru `
           -RedirectStandardOutput "logs\sims_run_${stamp}_etr.out" -RedirectStandardError "logs\sims_run_${stamp}_etr.err"
    if (-not $e.WaitForExit(600000)) { & taskkill /PID $e.Id /T /F | Out-Null; Log "ETR auto pull passed 10 min: stopped" }
    Get-Content "logs\sims_run_${stamp}_etr.out", "logs\sims_run_${stamp}_etr.err" -ErrorAction SilentlyContinue | Out-File $log -Append -Encoding utf8
    Remove-Item "logs\sims_run_${stamp}_etr.out", "logs\sims_run_${stamp}_etr.err" -ErrorAction SilentlyContinue
    Log "ETR auto pull exit $($e.ExitCode)"
  }
  # ---- 4. sims, 60-minute cap ----
  $a = @("auto_sims.R") + $RArgs   # no Rotowire fallback (3 Dec 2026)
  Log "Rscript $($a -join ' ')"
  $out = "logs\sims_run_${stamp}_r.out"; $err = "logs\sims_run_${stamp}_r.err"
  $p = Start-Process -FilePath $R -ArgumentList $a -WorkingDirectory $F1C -NoNewWindow -PassThru `
         -RedirectStandardOutput $out -RedirectStandardError $err
  $null = $p.Handle   # keep the handle so ExitCode is readable after exit
  $timedOut = -not $p.WaitForExit(3600000)
  if ($timedOut) { & taskkill /PID $p.Id /T /F | Out-Null; Start-Sleep -Seconds 3 }
  Get-Content $out, $err -ErrorAction SilentlyContinue | Out-File $log -Append -Encoding utf8
  Remove-Item $out, $err -ErrorAction SilentlyContinue
  $code = if ($timedOut) { 124 } else { $p.ExitCode }
  $text = Get-Content $log -Raw
  $result = (([regex]::Matches($text, '(?m)^RESULT:.*$') | Select-Object -Last 1).Value)
  if ($timedOut) { $result = "RESULT: TIMED OUT after 60 min, auto_sims.R killed"; Log $result }
  if (-not $result) { $result = "RESULT: (none - see log)" }
  $src = if ($text -match '(?m)^Rotowire week \d+') { "Rotowire" } elseif ($text -match '(?m)^ETR week \d+') { "ETR" } `
         elseif ($result -match '\((ETR|Rotowire)\)') { $Matches[1] } else { "?" }
  Log "exit $code; $($result.Trim()); projections $src"
  Summary $code $result.Trim() $src
  exit $code
} finally {
  if ((Test-Path $LOCK) -and ((Get-Content $LOCK -TotalCount 1) -eq "$PID")) { Remove-Item $LOCK -ErrorAction SilentlyContinue }
}
