# Registers the three F1C sims tasks (Andrew, 30 Nov 2026). Run once:
#   powershell -NoProfile -ExecutionPolicy Bypass -File register_sims_tasks.ps1
# Copies the settings of the existing "F1C weekly report" task (interactive token as Andrew, WakeToRun, StartWhenAvailable,
# runs on battery, ignore-new) with a 2-hour limit, running GTS\Common\tasks\F1C_Sims_Run.cmd -TryEtr. Re-running replaces them.
$base = (schtasks /query /tn "F1C weekly report" /xml) -join "`n"
$defs = @(
  @{n = "F1C sims Tue 9 PM";     d = "Tuesday";   t = "21:00:00"; s = "2026-12-01"},
  @{n = "F1C sims Wed 12:15 PM"; d = "Wednesday"; t = "12:15:00"; s = "2026-12-02"},
  @{n = "F1C sims Wed 9 PM";     d = "Wednesday"; t = "21:00:00"; s = "2026-12-02"})
foreach ($x in $defs) {
  $xml = $base -replace '<Description>.*?</Description>', "<Description>F1C weekly sims, no Claude (sims_run.ps1 -TryEtr: Claude-free ETR pull, else saved-login ETR, else Rotowire; 60-min cap; pushes Sim Center + live page). Andrew approved 30 Nov 2026.</Description>" `
              -replace '<URI>.*?</URI>', "<URI>\$($x.n)</URI>" `
              -replace '<StartBoundary>.*?</StartBoundary>', "<StartBoundary>$($x.s)T$($x.t)-05:00</StartBoundary>" `
              -replace '<Tuesday />', "<$($x.d) />" `
              -replace '<ExecutionTimeLimit>PT8H</ExecutionTimeLimit>', '<ExecutionTimeLimit>PT2H</ExecutionTimeLimit>' `
              -replace 'F1C_Weekly_Report\.cmd(&quot;|")', 'F1C_Sims_Run.cmd$1 -TryEtr' `
              -replace 'encoding="UTF-16"', ''
  Register-ScheduledTask -TaskName $x.n -Xml $xml -Force | Out-Null
}
Get-ScheduledTask -TaskName "F1C*" | ForEach-Object {
  $i = $_ | Get-ScheduledTaskInfo
  [pscustomobject]@{ Task = $_.TaskName; Next = $i.NextRunTime; LastResult = $i.LastTaskResult; Wake = $_.Settings.WakeToRun }
} | Format-Table -AutoSize
