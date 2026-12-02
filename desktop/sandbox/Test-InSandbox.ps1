<#
.SYNOPSIS
  Tests an LCQC desktop release on a clean Windows in Windows Sandbox (step 4 of the release checklist).

.DESCRIPTION
  Run on the build PC, from the package root:

      powershell -ExecutionPolicy Bypass -File desktop\sandbox\Test-InSandbox.ps1

  It writes a Windows Sandbox configuration, starts the sandbox and waits. Inside the sandbox the same
  script runs unattended (with -Inside):
    1. reports the clean PC: no R; whether the WebView2 runtime is there
    2. downloads the installer from the GitHub release (or takes the local build) and checks its SHA-256
    3. installs it silently, per user, and checks the files and shortcuts
    4. runs LCQC's self-test and smoke test
    5. starts the app as a user would, takes a screenshot, closes the window and checks that R stopped
    6. if the WebView2 runtime was missing: installs it and repeats 4-5 in the app's own window
    7. uninstalls, and checks that the app and shortcuts are gone and the user's data is kept
    8. unzips the portable zip and smoke-tests that copy
  Results (SUMMARY.txt, logs, screenshots) land in <build>\sandbox-test\run-<time>. The sandbox shuts itself
  down at the end (-KeepOpen leaves it open). Needs Windows 10/11 Pro or Enterprise with Windows Sandbox on.

.PARAMETER LocalBuild
  Test the installer in the build folder instead of the one published on GitHub.
#>
param(
  [switch]$Inside,
  [string]$BuildDir,
  [string]$Version,
  [switch]$LocalBuild,
  [switch]$KeepOpen,
  [int]$MemoryMB = 6144,
  [int]$TimeoutMin = 90
)

$Repo = 'Deniz-Koseoglu/lcqc'

# ===================================================================================================== host
if (-not $Inside) {
  $ErrorActionPreference = 'Stop'
  $here = Split-Path -Parent $MyInvocation.MyCommand.Path
  $root = Split-Path -Parent (Split-Path -Parent $here)
  if (-not $Version) {
    $Version = ((Get-Content (Join-Path $root 'DESCRIPTION')) -match '^Version:')[0] -replace '^Version:\s*', ''
  }
  if (-not $BuildDir) { $BuildDir = (Split-Path -Qualifier $root) + '\LCQC-desktop-build' }
  $sbExe = Join-Path $env:windir 'System32\WindowsSandbox.exe'
  if (-not (Test-Path $sbExe)) {
    throw ('Windows Sandbox is not available. Turn it on (Windows features > Windows Sandbox, or as administrator: ' +
           'Enable-WindowsOptionalFeature -Online -FeatureName Containers-DisposableClientVM -All) and restart.')
  }
  if (Get-Process WindowsSandbox, WindowsSandboxClient -ErrorAction SilentlyContinue) {
    throw 'Windows Sandbox is already running, and only one can run at a time. Close it first.'
  }
  $setup = "LCQC-$Version-win64-setup.exe"; $zip = "LCQC-$Version-win64-portable.zip"
  foreach ($f in $setup, $zip) { if (-not (Test-Path (Join-Path $BuildDir $f))) { throw "$f not found in $BuildDir" } }

  $params = [ordered]@{ version = $Version; setup = $setup; zip = $zip; url = $null; sha256 = $null; keepOpen = [bool]$KeepOpen }
  $localSha = (Get-FileHash (Join-Path $BuildDir $setup) -Algorithm SHA256).Hash.ToLower()
  if (-not $LocalBuild) {
    try {
      [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
      $rel = Invoke-RestMethod "https://api.github.com/repos/$Repo/releases/tags/v$Version" -Headers @{ 'User-Agent' = 'LCQC-sandbox-test' }
      $a = $rel.assets | Where-Object { $_.name -eq $setup }
      if ($a) {
        $params.url = $a.browser_download_url
        if ($a.digest) { $params.sha256 = $a.digest -replace '^sha256:', '' }
      } else { Write-Warning "Release v$Version has no $setup; testing the local build." }
    } catch { Write-Warning "No GitHub release v$Version ($($_.Exception.Message)); testing the local build." }
  }
  if (-not $params.sha256) { $params.sha256 = $localSha }
  elseif ($params.sha256 -ne $localSha) { Write-Warning 'The local installer differs from the published one; the sandbox tests the published one.' }

  $run = Join-Path $BuildDir ('sandbox-test\run-' + (Get-Date -Format 'yyyyMMdd-HHmmss'))
  New-Item -ItemType Directory -Force $run | Out-Null
  $params | ConvertTo-Json | Set-Content (Join-Path $run 'params.json') -Encoding UTF8

  function X([string]$s) { [Security.SecurityElement]::Escape($s) }
  $wsbFile = Join-Path $run 'LCQC-test.wsb'
  @"
<Configuration>
  <MemoryInMB>$MemoryMB</MemoryInMB>
  <Networking>Enable</Networking>
  <MappedFolders>
    <MappedFolder><HostFolder>$(X $BuildDir)</HostFolder><SandboxFolder>C:\sbtest\build</SandboxFolder><ReadOnly>true</ReadOnly></MappedFolder>
    <MappedFolder><HostFolder>$(X $here)</HostFolder><SandboxFolder>C:\sbtest\script</SandboxFolder><ReadOnly>true</ReadOnly></MappedFolder>
    <MappedFolder><HostFolder>$(X $run)</HostFolder><SandboxFolder>C:\sbtest\out</SandboxFolder><ReadOnly>false</ReadOnly></MappedFolder>
  </MappedFolders>
  <LogonCommand><Command>powershell.exe -NoProfile -ExecutionPolicy Bypass -File C:\sbtest\script\Test-InSandbox.ps1 -Inside</Command></LogonCommand>
</Configuration>
"@ | Set-Content $wsbFile -Encoding UTF8

  Write-Host "Testing LCQC $Version in Windows Sandbox ($(if ($params.url) { 'the published installer' } else { 'the local build' }))."
  Write-Host 'The test runs by itself (about 30 minutes). Leave the sandbox window open (not minimised) so the screenshots work.'
  Write-Host "Results: $run"
  Start-Process $sbExe -ArgumentList ('"' + $wsbFile + '"')
  $start = Get-Date; $deadline = $start.AddMinutes($TimeoutMin); $done = Join-Path $run 'DONE'
  while (-not (Test-Path $done)) {
    Start-Sleep 10
    if ((Get-Date) -gt $deadline) { Write-Warning "No result after $TimeoutMin minutes."; break }
    if (((Get-Date) - $start).TotalMinutes -gt 3 -and -not (Get-Process WindowsSandboxClient, WindowsSandbox -ErrorAction SilentlyContinue)) {
      Write-Warning 'The sandbox closed before the test finished.'; break
    }
  }
  $sum = Join-Path $run 'SUMMARY.txt'
  if (Test-Path $sum) { Get-Content $sum -Encoding UTF8 | Write-Host }
  if ((Test-Path $done) -and (Test-Path $sum) -and -not (Select-String -Path $sum -Pattern '^\[FAIL\]' -Quiet)) { exit 0 } else { exit 1 }
}

# ================================================================================================== sandbox
$ErrorActionPreference = 'Continue'
$ProgressPreference = 'SilentlyContinue'
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
$out = 'C:\sbtest\out'; $build = 'C:\sbtest\build'
$summary = Join-Path $out 'SUMMARY.txt'
$p = Get-Content (Join-Path $out 'params.json') -Raw | ConvertFrom-Json
Start-Transcript (Join-Path $out 'transcript.txt') | Out-Null
$logDir = Join-Path $env:LOCALAPPDATA 'LCQC\desktop\logs'
$sm = [Environment]::GetFolderPath('Programs'); $desk = [Environment]::GetFolderPath('Desktop')
$script:fails = 0

function Write-Line([string]$line) { Write-Host $line; Add-Content -Path $summary -Value $line -Encoding UTF8 }
function Step([string]$name, $ok, [string]$detail) {
  if (-not $ok) { $script:fails++ }
  Write-Line (('{0} {1}' -f $(if ($ok) { '[PASS]' } else { '[FAIL]' }), $name) + $(if ($detail) { " - $detail" } else { '' }))
}
function Info([string]$name, [string]$detail) { Write-Line "[INFO] $name - $detail" }
function Secs($t0) { [int]((Get-Date) - $t0).TotalSeconds }

# Start an exe and wait for it; returns its exit code, or -999 on timeout (the process is then killed).
function Invoke-Exe([string]$exe, [string[]]$arguments, [int]$timeoutSec) {
  $pr = Start-Process -FilePath $exe -ArgumentList $arguments -PassThru
  $null = $pr.Handle   # keeps the handle open, so ExitCode is readable after the process ends
  if (-not $pr.WaitForExit($timeoutSec * 1000)) { try { $pr.Kill() } catch { }; return -999 }
  return $pr.ExitCode
}
function Get-WebView2Version {
  $id = '{F3017226-FE2A-4295-8BDF-00C3A9A7E4C5}'
  foreach ($k in "HKLM:\SOFTWARE\WOW6432Node\Microsoft\EdgeUpdate\Clients\$id", "HKLM:\SOFTWARE\Microsoft\EdgeUpdate\Clients\$id",
                 "HKCU:\Software\Microsoft\EdgeUpdate\Clients\$id") {
    $v = (Get-ItemProperty $k -ErrorAction SilentlyContinue).pv
    if ($v -and $v -ne '0.0.0.0') { return $v }
  }
  return $null
}
function Get-NewestLog([string]$pattern, [datetime]$since) {
  Get-ChildItem $logDir -Filter $pattern -ErrorAction SilentlyContinue |
    Where-Object { $_.LastWriteTime -ge $since } | Sort-Object LastWriteTime | Select-Object -Last 1
}
function Save-Screenshot([string]$name) {
  try {
    Add-Type -AssemblyName System.Windows.Forms, System.Drawing
    $b = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds
    $bmp = New-Object System.Drawing.Bitmap $b.Width, $b.Height
    $g = [System.Drawing.Graphics]::FromImage($bmp)
    $g.CopyFromScreen($b.Location, [System.Drawing.Point]::Empty, $b.Size)
    $bmp.Save((Join-Path $out "$name.png"), [System.Drawing.Imaging.ImageFormat]::Png)
    $g.Dispose(); $bmp.Dispose()
  } catch { Write-Host "screenshot failed: $_" }
}
function Stop-Leftovers { Get-Process LCQC, Rterm, Rscript, R -ErrorAction SilentlyContinue | Stop-Process -Force -ErrorAction SilentlyContinue }
function Copy-Logs { if (Test-Path $logDir) { Copy-Item $logDir (Join-Path $out 'logs') -Recurse -Force -ErrorAction SilentlyContinue } }

function Test-Smoke([string]$exe, [string]$label) {
  $t0 = Get-Date
  $rc = Invoke-Exe $exe @('--smoke-test', '--timeout=600') 900
  $lf = Get-NewestLog '*-smoke.log' $t0
  $how = if ($lf) { (Select-String -Path $lf.FullName -Pattern 'SMOKE: (.*) session connected' | Select-Object -First 1).Matches.Groups[1].Value } else { '' }
  $ready = if ($lf) { (Select-String -Path $lf.FullName -Pattern 'LCQC_READY.* after ([0-9.]+ s)' | Select-Object -First 1).Matches.Groups[1].Value } else { '' }
  Step "Smoke test, $label (real session, access key, clean quit)" ($rc -eq 0) "exit $rc, $(Secs $t0) s; $how; R ready after $ready"
}

# Start the app as a user does, screenshot it, close its window and check that R stopped.
function Test-Launch([string]$exe, [string]$label) {
  $t0 = Get-Date
  $pr = Start-Process -FilePath $exe -PassThru
  $up = $false
  for ($i = 0; $i -lt 180; $i++) {
    Start-Sleep 2
    $lf = Get-ChildItem $logDir -Filter 'LCQC-*.log' -ErrorAction SilentlyContinue |
      Where-Object { $_.LastWriteTime -ge $t0 -and $_.Name -notmatch '-(smoke|selftest)\.log$' } | Sort-Object LastWriteTime | Select-Object -Last 1
    if ($lf -and (Select-String -Path $lf.FullName -Pattern 'App is up' -Quiet)) { $up = $true; break }
    if ($pr.HasExited) { break }
  }
  $upSec = Secs $t0
  Step "App starts, $label" $up $(if ($up) { "ready after $upSec s" } else { "not up after $upSec s" })
  if (-not $up) { Save-Screenshot "app-$label-failed"; Stop-Leftovers; return }
  Start-Sleep 90   # module start-up behind the app's loading screen
  Save-Screenshot "app-$label"
  $mode = if ($lf -and (Select-String -Path $lf.FullName -Pattern 'opens in the web browser|Falling back to the web browser|Opened app window|Opened default browser' -Quiet)) { 'browser window (fallback)' } else { 'own window (WebView2)' }
  Info "App window, $label" "$mode; screenshot app-$label.png"
  # Close the way a user does: the app's window (in browser mode: the browser window).
  $null = $pr.CloseMainWindow()
  if (-not $pr.WaitForExit(30000)) {
    Get-Process msedge, chrome -ErrorAction SilentlyContinue | ForEach-Object { $null = $_.CloseMainWindow() }
    $null = $pr.WaitForExit(90000)
  }
  Start-Sleep 5
  $left = @(Get-Process Rterm, Rscript, R -ErrorAction SilentlyContinue)
  Step "Closing the window stops LCQC and R, $label" ($pr.HasExited -and $left.Count -eq 0) "launcher exited: $($pr.HasExited); R processes left: $($left.Count)"
  Stop-Leftovers
}

try {
  Start-Sleep 15   # let the sandbox desktop finish starting
  Write-Line "LCQC $($p.version) - Windows Sandbox test, $(Get-Date -Format 'yyyy-MM-dd HH:mm')"

  # 1. The clean PC -------------------------------------------------------------------------------------
  $os = Get-CimInstance Win32_OperatingSystem
  Info 'Windows' ("{0} {1}, {2:N1} GB RAM" -f $os.Caption, $os.Version, ($os.TotalVisibleMemorySize / 1MB))
  $hasR = (Test-Path "$env:ProgramFiles\R") -or [bool](Get-Command Rscript.exe -ErrorAction SilentlyContinue)
    Step 'Clean PC: no R installed' (-not $hasR) "R: $hasR"
  $wv2 = Get-WebView2Version
  Info 'WebView2 runtime' $(if ($wv2) { $wv2 } else { 'not installed (the app falls back to a browser window)' })
  Info 'Microsoft Edge' $(if (Test-Path "${env:ProgramFiles(x86)}\Microsoft\Edge\Application\msedge.exe") { 'installed' } else { 'not installed' })

  # 2. The installer -----------------------------------------------------------------------------------
  $setup = Join-Path $env:TEMP $p.setup; $src = 'local build'
  if ($p.url) {
    try { $t0 = Get-Date; Invoke-WebRequest $p.url -OutFile $setup -UseBasicParsing; $src = "downloaded from the GitHub release in $(Secs $t0) s" }
    catch { $src = "local build (download failed: $($_.Exception.Message))" }
  }
  if (-not (Test-Path $setup)) { Copy-Item (Join-Path $build $p.setup) $setup }
  $sha = (Get-FileHash $setup -Algorithm SHA256).Hash.ToLower()
  Step 'Installer obtained, SHA-256 matches the published one' ($sha -eq $p.sha256) ("{0}, {1:N0} MB" -f $src, ((Get-Item $setup).Length / 1MB))

  # 3. Install -----------------------------------------------------------------------------------------
  $t0 = Get-Date
  $rc = Invoke-Exe $setup @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', "/LOG=$out\setup-install.log") 1200
  $key = Get-ChildItem 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall' -ErrorAction SilentlyContinue |
    Where-Object { (Get-ItemProperty $_.PSPath).DisplayName -like 'LCQC*' } | Select-Object -First 1
  $appDir = if ($key) { ((Get-ItemProperty $key.PSPath).InstallLocation).TrimEnd('\') } else { Join-Path $env:LOCALAPPDATA 'Programs\LCQC' }
  $exe = Join-Path $appDir 'LCQC.exe'
  Step 'Silent per-user install' ($rc -eq 0 -and (Test-Path $exe)) "exit $rc, $(Secs $t0) s, into $appDir"
  $links = @(Get-ChildItem $sm, $desk -Filter 'LCQC*.lnk' -ErrorAction SilentlyContinue | ForEach-Object Name)
  Step 'Start menu and desktop shortcuts' ((Test-Path "$sm\LCQC.lnk") -and (Test-Path "$desk\LCQC.lnk")) ($links -join ', ')
  if (-not (Test-Path $exe)) { throw 'not installed; stopping' }

  # 4. Self-test and smoke test ------------------------------------------------------------------------
  $t0 = Get-Date
  $rc = Invoke-Exe $exe @('--selftest', '--quiet', '--timeout=900') 1200
  Step 'Self-test (file import, processing, PDF report, every module)' ($rc -eq 0) "exit $rc, $(Secs $t0) s"
  $lf = Get-NewestLog '*-selftest.log' $t0
  if ($lf) { Select-String -Path $lf.FullName -Pattern '\[(PASS|WARN|FAIL)\]' | ForEach-Object { Write-Line ('       ' + $_.Line.Trim()) } }
  Test-Smoke $exe 'installed app'

  # 5. Start it like a user ----------------------------------------------------------------------------
  Test-Launch $exe $(if ($wv2) { 'webview2' } else { 'no-webview2' })

  # 6. Without WebView2 at first? Install it and test the app's own window too ---------------------------
  if (-not $wv2) {
    $bs = Join-Path $env:TEMP 'MicrosoftEdgeWebview2Setup.exe'
    try {
      Invoke-WebRequest 'https://go.microsoft.com/fwlink/p/?LinkId=2124703' -OutFile $bs -UseBasicParsing
      $rc = Invoke-Exe $bs @('/silent', '/install') 900
    } catch { $rc = "download failed: $($_.Exception.Message)" }
    $wv2 = Get-WebView2Version
    Step 'WebView2 runtime installed (to test the app window)' ([bool]$wv2) "exit $rc, version $wv2"
    if ($wv2) { Test-Smoke $exe 'with WebView2'; Test-Launch $exe 'webview2' }
  }
  Copy-Logs

  # 7. Uninstall ---------------------------------------------------------------------------------------
  $userData = Join-Path $env:APPDATA 'R\data\R\LCQC'
  New-Item -ItemType Directory -Force $userData | Out-Null
  Set-Content (Join-Path $userData 'sandbox-test-user-file.txt') 'stands in for saved settings' -Encoding UTF8
  $t0 = Get-Date
  $rc = Invoke-Exe (Join-Path $appDir 'unins000.exe') @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', "/LOG=$out\setup-uninstall.log") 900
  for ($i = 0; $i -lt 60 -and (Test-Path $exe); $i++) { Start-Sleep 3 }   # the uninstaller finishes in a copy of itself
  $gone = -not (Test-Path $exe) -and -not (Test-Path "$sm\LCQC.lnk") -and -not (Test-Path "$desk\LCQC.lnk")
  Step 'Uninstall removes the app and its shortcuts' $gone "exit $rc, $(Secs $t0) s; app folder still there: $(Test-Path $appDir)"
  Step "Uninstall keeps the user's data" (Test-Path (Join-Path $userData 'sandbox-test-user-file.txt')) $userData

  # 8. Portable zip ------------------------------------------------------------------------------------
  $pd = 'C:\LCQC-portable'
  New-Item -ItemType Directory -Force $pd | Out-Null
  $t0 = Get-Date
  & "$env:windir\System32\tar.exe" -xf (Join-Path $build $p.zip) -C $pd
  $pexe = Get-ChildItem $pd -Filter 'LCQC.exe' -Recurse -Depth 2 -ErrorAction SilentlyContinue | Select-Object -First 1
  Step 'Portable zip unpacks' ([bool]$pexe) "$(Secs $t0) s"
  if ($pexe) { Test-Smoke $pexe.FullName 'portable copy' }
} catch {
  Step 'Test script' $false "stopped: $($_.Exception.Message)"
  Save-Screenshot 'error'
} finally {
  Copy-Logs
  Write-Line $(if ($script:fails -eq 0) { 'RESULT: all checks passed' } else { "RESULT: $($script:fails) check(s) failed" })
  Stop-Transcript | Out-Null
  Set-Content (Join-Path $out 'DONE') 'done'
  if (-not $p.keepOpen) { shutdown.exe /s /t 5 }
}
