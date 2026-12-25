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

.PARAMETER BuildDir
  The build folder (default <drive of the package>:\LCQC-desktop-build).

.PARAMETER ResultsDir
  Where the run-<time> results folder goes (default <BuildDir>\sandbox-test).

.PARAMETER UserTests
  Also test other Windows users (about 40 minutes more), inside the sandbox only: it creates local users there,
  changes the sandbox's 8.3 short-name setting and sets LCQC_DB_PATH for one launcher run. Each user installs LCQC
  per user and runs it through Start-Process -Credential; database checks run headless, with UserProbe.R in place
  of the user's app\selftest.R for one run (so R gets exactly the launcher's environment).
    9.  a user with a non-ASCII name while 8.3 short names are on: LCQC_DATA_DIR is the ASCII short form of
        %LOCALAPPDATA%\LCQC, the self-test passes (data folder, Documents folder, database), and "Create in
        Documents" proposes the user's real Documents folder
    10. 8.3 names off (fsutil 8dot3name set 1), user "Tuerker Ayan" (with u-umlaut): LCQC_DATA_DIR is
        %ProgramData%\LCQC\users\<SID>, readable by that user, SYSTEM and Administrators only; self-test; a database
        created in Documents reopens after a restart from preferences.json in that folder; LCQC_DB_PATH with
        non-ASCII letters reaches R unchanged (launch.R's "Database:" line) and its database opens; a second user
        gets a folder of its own and cannot read the first user's
    11. uninstalling (as each user) keeps the preferences, the outbox, the users\<SID> folder and the databases

.PARAMETER SkipStandard
  With -UserTests: skip steps 3-8 (the install/run/uninstall test as the sandbox's own user).
#>
param(
  [switch]$Inside,
  [string]$BuildDir,
  [string]$Version,
  [string]$ResultsDir,
  [switch]$LocalBuild,
  [switch]$KeepOpen,
  [switch]$UserTests,
  [switch]$SkipStandard,
  [int]$MemoryMB = 6144,
  [int]$TimeoutMin = 90,
  # Internal: one step of -UserTests, run as a test user (Tag = the user's folder under C:\Users\Public\lcqc-ut).
  [string]$UserStep,
  [string]$Tag,
  [string]$Mode,
  [switch]$WithDbEnv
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

  if ($SkipStandard -and -not $UserTests) { throw '-SkipStandard needs -UserTests.' }
  if ($UserTests -and -not $PSBoundParameters.ContainsKey('TimeoutMin')) { $TimeoutMin = 150 }
  $params = [ordered]@{ version = $Version; setup = $setup; zip = $zip; url = $null; sha256 = $null; keepOpen = [bool]$KeepOpen
                        userTests = [bool]$UserTests; skipStandard = [bool]$SkipStandard }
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

  if (-not $ResultsDir) { $ResultsDir = Join-Path $BuildDir 'sandbox-test' }
  $run = Join-Path $ResultsDir ('run-' + (Get-Date -Format 'yyyyMMdd-HHmmss'))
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
  Write-Host "The test runs by itself (about $(if ($SkipStandard) { 40 } elseif ($UserTests) { 70 } else { 30 }) minutes). Leave the sandbox window open (not minimised) so the screenshots work."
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
$utRoot = 'C:\Users\Public\lcqc-ut'   # -UserTests: shared by the sandbox's own user and the test users
Add-Type -Namespace LcqcSb -Name Native -MemberDefinition @'
[DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
public static extern uint GetShortPathName(string longPath, System.Text.StringBuilder shortPath, uint size);
'@
# The 8.3 short form of an existing path, as the launcher uses it: $null unless it is ASCII without spaces (Windows
# keeps the long name of each part that has no short name).
function Get-ShortPath([string]$path) {
  $sb = New-Object System.Text.StringBuilder 1024
  $n = [LcqcSb.Native]::GetShortPathName($path, $sb, 1024)
  if ($n -eq 0 -or $n -ge 1024) { return $null }
  $s = $sb.ToString()
  if ($s -match '[^\x00-\x7f]' -or $s -match ' ') { return $null }
  return $s
}
function Test-Ascii([string]$s) { return ($s -notmatch '[^\x00-\x7f]') }
function Write-Utf8([string]$file, [string]$text) { [IO.File]::WriteAllText($file, $text, (New-Object Text.UTF8Encoding $false)) }

# ------------------------------------------------------------------------------- -UserTests: one step as a test user
if ($UserStep) {
  $q = Get-Content (Join-Path $utRoot 'ut-params.json') -Raw -Encoding UTF8 | ConvertFrom-Json
  $o = Join-Path $utRoot $Tag
  $r = [ordered]@{ step = $UserStep; mode = $Mode; ok = $false; detail = '' }
  try {
    # The environment a logon gives this user (Start-Process -Credential may hand down the caller's TEMP etc.).
    $local = [Environment]::GetFolderPath('LocalApplicationData'); $prof = [Environment]::GetFolderPath('UserProfile')
    $r.inherited = [ordered]@{ TEMP = $env:TEMP; LOCALAPPDATA = $env:LOCALAPPDATA; USERPROFILE = $env:USERPROFILE }
    $tmp = Join-Path $local 'Temp'; New-Item -ItemType Directory -Force $tmp | Out-Null
    $env:TEMP = $tmp; $env:TMP = $tmp; $env:LOCALAPPDATA = $local; $env:USERPROFILE = $prof
    $env:APPDATA = [Environment]::GetFolderPath('ApplicationData'); $env:USERNAME = [Environment]::UserName
    $env:HOMEDRIVE = $prof.Substring(0, 2); $env:HOMEPATH = $prof.Substring(2)
    Remove-Item Env:LCQC_DB_PATH -ErrorAction SilentlyContinue
    if ($WithDbEnv) {
      $env:LCQC_DB_PATH = (Get-Content $q.envPathFile -Encoding UTF8 | Select-Object -First 1)
      $r.LCQC_DB_PATH = $env:LCQC_DB_PATH
    }
    $logs = Join-Path $local 'LCQC\desktop\logs'
    $key = Get-ChildItem 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall' -ErrorAction SilentlyContinue |
      Where-Object { (Get-ItemProperty $_.PSPath).DisplayName -like 'LCQC*' } | Select-Object -First 1
    $appDir = if ($key) { ((Get-ItemProperty $key.PSPath).InstallLocation).TrimEnd('\') } else { $null }
    $exe = if ($appDir) { Join-Path $appDir 'LCQC.exe' } else { $null }
    function Invoke-Lcqc([string[]]$a, [int]$sec) {
      $t0 = Get-Date
      $pr = Start-Process -FilePath $exe -ArgumentList $a -PassThru
      $null = $pr.Handle
      $rc = if ($pr.WaitForExit($sec * 1000)) { $pr.ExitCode } else { try { $pr.Kill() } catch { }; -999 }
      $lf = Get-ChildItem $logs -Filter 'LCQC-*.log' -ErrorAction SilentlyContinue | Where-Object { $_.LastWriteTime -ge $t0 } |
        Sort-Object LastWriteTime | Select-Object -Last 1
      if (Test-Path $logs) {
        New-Item -ItemType Directory -Force (Join-Path $o 'logs') | Out-Null
        Copy-Item (Join-Path $logs '*') (Join-Path $o 'logs') -Recurse -Force -ErrorAction SilentlyContinue
      }
      $r.exit = $rc; $r.seconds = [int]((Get-Date) - $t0).TotalSeconds
      $r.log = if ($lf) { $lf.Name } else { $null }
      return $rc
    }
    switch ($UserStep) {
      'whoami' {
        $id = [Security.Principal.WindowsIdentity]::GetCurrent()
        $r.user = $id.Name; $r.sid = $id.User.Value
        $r.localappdata = $local; $r.profile = $prof; $r.documents = [Environment]::GetFolderPath('MyDocuments')
        $r.localappdata_short = Get-ShortPath $local; $r.profile_short = Get-ShortPath $prof
        $r.ok = $true
      }
      'install' {
        $t0 = Get-Date
        $pr = Start-Process -FilePath (Join-Path $utRoot $q.setup) -PassThru -ArgumentList @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', "/LOG=$o\setup-install.log")
        $null = $pr.Handle; $null = $pr.WaitForExit(1200000); $r.exit = $pr.ExitCode; $r.seconds = [int]((Get-Date) - $t0).TotalSeconds
        $key = Get-ChildItem 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall' -ErrorAction SilentlyContinue |
          Where-Object { (Get-ItemProperty $_.PSPath).DisplayName -like 'LCQC*' } | Select-Object -First 1
        $r.appDir = if ($key) { ((Get-ItemProperty $key.PSPath).InstallLocation).TrimEnd('\') } else { $null }
        $r.ok = ($r.exit -eq 0) -and $r.appDir -and (Test-Path (Join-Path $r.appDir 'LCQC.exe'))
      }
      'selftest' { $r.ok = ((Invoke-Lcqc @('--selftest', '--quiet', '--timeout=900') 1500) -eq 0) }
      'smoke' { $r.ok = ((Invoke-Lcqc @('--smoke-test', '--timeout=600') 900) -eq 0) }
      'probe' {
        # UserProbe.R in place of app\selftest.R for one run (the user's own install: the user may write there).
        $st = Join-Path $appDir 'app\selftest.R'; $orig = "$st.orig"
        Copy-Item $st $orig -Force
        try {
          Copy-Item (Join-Path $utRoot 'UserProbe.R') $st -Force
          Write-Utf8 (Join-Path $appDir 'app\sbprobe.json') (@{ mode = $Mode; out = $o; expect_env_path_file = $q.envPathFile } | ConvertTo-Json)
          $r.ok = ((Invoke-Lcqc @('--selftest', '--quiet', '--timeout=900') 1500) -eq 0)
        } finally {
          Copy-Item $orig $st -Force; Remove-Item $orig, (Join-Path $appDir 'app\sbprobe.json') -Force -ErrorAction SilentlyContinue
        }
      }
      'tryread' {
        # Another user's private data folder: listing it and reading its preferences.json must both be refused.
        $dir = $q.tryRead
        $why = { param($e) $x = $e.Exception; if ($x.InnerException) { $x = $x.InnerException }; 'refused: ' + $x.GetType().Name + ': ' + $x.Message }
        $list = try { $null = Get-ChildItem -LiteralPath $dir -Force -ErrorAction Stop; 'listed' } catch { & $why $_ }
        $read = try { $null = [IO.File]::ReadAllBytes((Join-Path $dir 'preferences.json')); 'read' } catch { & $why $_ }
        $r.list = $list; $r.read = $read
        $r.ok = ($list -match 'UnauthorizedAccess|denied') -and ($read -match 'UnauthorizedAccess|denied')
      }
      'uninstall' {
        $t0 = Get-Date
        $pr = Start-Process -FilePath (Join-Path $appDir 'unins000.exe') -PassThru -ArgumentList @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', "/LOG=$o\setup-uninstall.log")
        $null = $pr.Handle; $null = $pr.WaitForExit(900000); $r.exit = $pr.ExitCode
        for ($i = 0; $i -lt 60 -and (Test-Path $exe); $i++) { Start-Sleep 3 }   # the uninstaller finishes in a copy of itself
        $r.seconds = [int]((Get-Date) - $t0).TotalSeconds
        $r.ok = -not (Test-Path $exe)
      }
      default { throw "unknown step $UserStep" }
    }
  } catch { $r.detail = "error: $($_.Exception.Message)" }
  $name = 'step-' + $UserStep + $(if ($Mode) { "-$Mode" } else { '' }) + '.json'
  Write-Utf8 (Join-Path $o $name) ($r | ConvertTo-Json -Depth 4)
  exit 0
}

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
function Stop-Leftovers {
  Get-Process LCQC, Rterm, Rscript, R -ErrorAction SilentlyContinue | Stop-Process -Force -ErrorAction SilentlyContinue
  # (-UserTests: those of a test user may need taskkill)
  foreach ($n in 'LCQC.exe', 'Rscript.exe', 'Rterm.exe') { & taskkill.exe /F /IM $n 2>&1 | Out-Null }
}
function Copy-Logs {
  if (Test-Path $logDir) {
    New-Item -ItemType Directory -Force (Join-Path $out 'logs') | Out-Null
    Copy-Item (Join-Path $logDir '*') (Join-Path $out 'logs') -Recurse -Force -ErrorAction SilentlyContinue
  }
}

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

# ------------------------------------------------------------------------------------- -UserTests (steps 9-11)
# A local user of the sandbox (in group Users; a random password). Names are built from [char] codes: this file
# stays ASCII, which Windows PowerShell 5.1 reads correctly without a BOM.
function New-TestUser([string]$name, [string]$tag) {
  $pw = 'Lcqc-Sb-' + [guid]::NewGuid().ToString('N').Substring(0, 12) + '!'
  $sec = ConvertTo-SecureString $pw -AsPlainText -Force
  New-LocalUser -Name $name -Password $sec -PasswordNeverExpires -AccountNeverExpires -ErrorAction Stop | Out-Null
  Add-LocalGroupMember -SID 'S-1-5-32-545' -Member $name -ErrorAction Stop
  New-Item -ItemType Directory -Force (Join-Path $utRoot $tag) | Out-Null
  return @{ name = $name; tag = $tag; cred = New-Object Management.Automation.PSCredential ("$env:COMPUTERNAME\$name", $sec) }
}
# Runs one -UserStep of this script as the test user and returns its result (step-*.json).
function Invoke-AsUser($u, [string]$step, [string]$mode, [switch]$dbEnv, [int]$timeoutMin = 30) {
  $f = Join-Path (Join-Path $utRoot $u.tag) ('step-' + $step + $(if ($mode) { "-$mode" } else { '' }) + '.json')
  Remove-Item $f -Force -ErrorAction SilentlyContinue
  $a = @('-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', (Join-Path $utRoot 'Test-InSandbox.ps1'), '-Inside', '-UserStep', $step, '-Tag', $u.tag)
  if ($mode) { $a += @('-Mode', $mode) }
  if ($dbEnv) { $a += '-WithDbEnv' }
  try {
    $pr = Start-Process powershell.exe -Credential $u.cred -LoadUserProfile -WorkingDirectory $utRoot -ArgumentList $a -PassThru -WindowStyle Hidden -ErrorAction Stop
    # Polled by its id: the process belongs to the other user, so this user may not get a handle to wait on.
    $deadline = (Get-Date).AddMinutes($timeoutMin)
    while (Get-Process -Id $pr.Id -ErrorAction SilentlyContinue) {
      if ((Get-Date) -gt $deadline) { & taskkill.exe /F /T /PID $pr.Id 2>&1 | Out-Null; Stop-Leftovers; break }
      Start-Sleep 2
    }
  } catch { return [pscustomobject]@{ ok = $false; detail = "could not start as $($u.name): $($_.Exception.Message)" } }
  if (Test-Path $f) { return (Get-Content $f -Raw -Encoding UTF8 | ConvertFrom-Json) }
  return [pscustomobject]@{ ok = $false; detail = 'no result (the step did not finish)' }
}
function Read-Probe($u, [string]$mode) {
  $f = Join-Path (Join-Path $utRoot $u.tag) "probe-$mode.json"
  if (Test-Path $f) { return (Get-Content $f -Raw -Encoding UTF8 | ConvertFrom-Json) }
  return [pscustomobject]@{ ok = $false; errors = @('no probe-' + $mode + '.json') }
}
function Get-StepLog($u, $res) {
  if (-not $res.log) { return @() }
  $f = Join-Path (Join-Path $utRoot $u.tag) ('logs\' + $res.log)
  if (Test-Path $f) { return @(Get-Content $f -Encoding UTF8) } else { return @() }
}
# The self-test as the test user: overall result, its check lines, the new checks, and LCQC_DATA_DIR from the log.
function Test-UserSelftest($u, [string]$label) {
  $res = Invoke-AsUser $u 'selftest'
  Step "$label self-test" $res.ok "exit $($res.exit), $($res.seconds) s $($res.detail)"
  $log = Get-StepLog $u $res
  $log | Where-Object { $_ -match '\[(PASS|WARN|FAIL)\]' } | ForEach-Object { Write-Line ('       ' + ($_ -replace '^.*?\[R\]\s*', '').Trim()) }
  foreach ($c in 'Required packages load', 'Per-PC data folder', 'Documents folder for', 'Database \(create', '1\.4\.0 database', '1\.4\.0 analysis', '1\.4\.0 certificate', '1\.4\.0 trends') {
    $line = $log | Where-Object { $_ -match ('\[(PASS|FAIL)\] ' + $c) } | Select-Object -First 1
    Step "$label self-test line '$($c -replace '\\', '')'" ([bool]($line -match '\[PASS\]')) $(if ($line) { '' } else { 'line missing' })
  }
  $dl = $log | Where-Object { $_ -match 'LCQC_DATA_DIR=' } | Select-Object -First 1
  return $(if ($dl) { ($dl -replace '^.*LCQC_DATA_DIR=', '').Trim() } else { '' })
}
function Test-8dot3([string]$label) {
  $d = Join-Path $utRoot ('8dot3 probe ' + $label + ' ' + [char]0x00D6 + 'l' + [char]0x00E7 + [char]0x00FC + 'm')
  New-Item -ItemType Directory -Force $d | Out-Null
  return (Get-ShortPath $d)
}
function Get-AclSids([string]$dir) {
  $acl = Get-Acl -LiteralPath $dir
  $ids = @($acl.Access | ForEach-Object { $_.IdentityReference.Translate([Security.Principal.SecurityIdentifier]).Value } | Sort-Object -Unique)
  $names = @($acl.Access | ForEach-Object { "$($_.IdentityReference.Value):$($_.FileSystemRights)" })
  return @{ sids = $ids; names = ($names -join ', '); protected = $acl.AreAccessRulesProtected }
}

function Test-Users([string]$setupFile) {
  Write-Line ''
  Write-Line '--- Other Windows users (-UserTests) ---'
  $nameA = 'G' + [char]0x00F6 + 'k' + [char]0x00E7 + 'e ' + [char]0x015E + 'ah' + [char]0x0131 + 'n'   # Gokce Sahin with Turkish letters
  $nameB = 'T' + [char]0x00FC + 'rker Ayan'
  $nameC = 'Ay' + [char]0x015F + 'e Y' + [char]0x0131 + 'lmaz'
  $dbEnvPath = 'C:\' + [char]0x00D6 + 'l' + [char]0x00E7 + [char]0x00FC + 'm Verileri\Veri Taban' + [char]0x0131 + ' ' + [char]0x015E + 'ube\lcqc.sqlite'
  New-Item -ItemType Directory -Force $utRoot | Out-Null
  & icacls.exe $utRoot /grant '*S-1-5-32-545:(OI)(CI)M' | Out-Null
  Copy-Item (Join-Path $PSScriptRoot 'Test-InSandbox.ps1'), (Join-Path $PSScriptRoot 'UserProbe.R') $utRoot -Force
  Copy-Item $setupFile (Join-Path $utRoot $p.setup) -Force
  $envFile = Join-Path $utRoot 'envpath.txt'
  Write-Utf8 $envFile $dbEnvPath
  $utp = [ordered]@{ setup = $p.setup; envPathFile = $envFile; tryRead = '' }
  Write-Utf8 (Join-Path $utRoot 'ut-params.json') ($utp | ConvertTo-Json)

  # 9. User A: non-ASCII name, 8.3 short names on ------------------------------------------------------
  $s = Test-8dot3 'on'
  $q0 = (& fsutil.exe 8dot3name query C: 2>&1) -join ' '
  if (-not $s) { $null = & fsutil.exe 8dot3name set 0 2>&1; $s = Test-8dot3 'on2'; $q0 += ' -> fsutil 8dot3name set 0' }
  Step '8.3 short names are created (for user A)' ([bool]$s) "new folder's short name: $s; $q0"
  $A = New-TestUser $nameA 'a'
  $w = Invoke-AsUser $A 'whoami'
  Step "User A '$nameA' runs programs (Start-Process -Credential)" $w.ok "SID $($w.sid); profile $($w.profile) (8.3: $($w.profile_short)); Documents $($w.documents); TEMP handed down: $($w.inherited.TEMP) $($w.detail)"
  if (-not $w.ok) { return }
  $i = Invoke-AsUser $A 'install'
  Step 'User A: silent per-user install' $i.ok "exit $($i.exit), $($i.seconds) s, into $($i.appDir) $($i.detail)"
  if (-not $i.ok) { return }
  $ddA = Test-UserSelftest $A 'User A:'
  $wantA = if ($w.localappdata_short) { $w.localappdata_short + '\LCQC' } else { '(no short form)' }
  Step 'User A: LCQC_DATA_DIR is ASCII, the 8.3 short form of %LOCALAPPDATA%\LCQC' ($ddA -and (Test-Ascii $ddA) -and $ddA -eq $wantA) "LCQC_DATA_DIR=$ddA; %LOCALAPPDATA%=$($w.localappdata)"
  $pc = Invoke-AsUser $A 'probe' 'create'; $pj = Read-Probe $A 'create'
  $wantDb = Join-Path $w.documents 'LCQC Database\lcqc.sqlite'; $gotDb = "$($pj.default_path)" -replace '/', '\'
  Step 'User A: "Create in Documents" proposes the real Documents folder' ($gotDb -eq $wantDb) "proposed $gotDb (reason $($pj.default_path_reason)); Documents $($w.documents)"
  Step 'User A: database created there; preferences.json and outbox in LCQC_DATA_DIR' ($pc.ok -and $pj.ok -and $pj.prefs_exists) "preferences $($pj.prefs_file); outbox $($pj.outbox_dir); $($pj.errors -join '; ') $($pc.detail)"

  # 10. 8.3 names off; user B "Tuerker Ayan" -----------------------------------------------------------
  $fs = (& fsutil.exe 8dot3name set 1 2>&1) -join ' '
  $s = Test-8dot3 'off'
  if ($s) { $null = & fsutil.exe 8dot3name set 2 2>&1; $fs += ' | ' + ((& fsutil.exe 8dot3name set C: 1 2>&1) -join ' '); $s = Test-8dot3 'off2' }
  Step '8.3 short names off (fsutil 8dot3name set 1, in the sandbox)' (-not $s) "$fs; new folder's short name: $(if ($s) { $s } else { 'none' })"
  $B = New-TestUser $nameB 'b'
  $wb = Invoke-AsUser $B 'whoami'
  Step "User B '$nameB' runs programs; no 8.3 name for its profile" ($wb.ok -and -not $wb.profile_short) "SID $($wb.sid); profile $($wb.profile) (8.3: $(if ($wb.profile_short) { $wb.profile_short } else { 'none' })); Documents $($wb.documents) $($wb.detail)"
  if (-not $wb.ok) { return }
  $i = Invoke-AsUser $B 'install'
  Step 'User B: silent per-user install' $i.ok "exit $($i.exit), $($i.seconds) s, into $($i.appDir) $($i.detail)"
  if (-not $i.ok) { return }
  $ddB = Test-UserSelftest $B 'User B:'
  $wantB = Join-Path $env:ProgramData "LCQC\users\$($wb.sid)"
  Step 'User B: LCQC_DATA_DIR = %ProgramData%\LCQC\users\<SID>' ($ddB -eq $wantB) "LCQC_DATA_DIR=$ddB"
  if (Test-Path -LiteralPath $wantB) {
    $acl = Get-AclSids $wantB
    $okAcl = $acl.protected -and (@(Compare-Object $acl.sids (@($wb.sid, 'S-1-5-18', 'S-1-5-32-544') | Sort-Object)).Count -eq 0)
    Step 'User B: the folder is readable by that user, SYSTEM and Administrators only (inheritance off)' $okAcl "$($acl.names); protected: $($acl.protected)"
  } else { Step 'User B: the folder is readable by that user, SYSTEM and Administrators only (inheritance off)' $false "$wantB missing" }

  $e1 = Invoke-AsUser $B 'probe' 'envdb1' -dbEnv; $j1 = Read-Probe $B 'envdb1'
  Step 'LCQC_DB_PATH with non-ASCII letters reaches R unchanged; it is the database in effect' ($e1.ok -and $j1.ok -and $j1.env_unchanged) "set: $dbEnvPath; R: $($j1.env.LCQC_DB_PATH) (source $($j1.resolved_source)); $($j1.errors -join '; ')"
  $sm = Invoke-AsUser $B 'smoke' -dbEnv
  $log = Get-StepLog $B $sm
  $dbLine = $log | Where-Object { $_ -match 'Database: data folder' } | Select-Object -First 1
  $lcLine = $log | Where-Object { $_ -match 'LCQC_DB_PATH=' } | Select-Object -First 1
  Step 'Smoke test as user B, with LCQC_DB_PATH set' $sm.ok "exit $($sm.exit), $($sm.seconds) s $($sm.detail)"
  Step "launch.R's 'Database:' log line has LCQC_DB_PATH unchanged" ($dbLine -and $dbLine.Contains('LCQC_DB_PATH ' + $dbEnvPath)) "$(($dbLine -replace '^.*?Database:', 'Database:').Trim()) | launcher: $(($lcLine -replace '^.*?LCQC_DB_PATH=', 'LCQC_DB_PATH=').Trim())"
  $e2 = Invoke-AsUser $B 'probe' 'envdb2' -dbEnv; $j2 = Read-Probe $B 'envdb2'
  Step 'The LCQC_DB_PATH database opens (another R process)' ($e2.ok -and $j2.ok) "state $($j2.db_state), uid $($j2.db_uid); $($j2.errors -join '; ')"

  $pc = Invoke-AsUser $B 'probe' 'create'; $pj = Read-Probe $B 'create'
  $wantDb = Join-Path $wb.documents 'LCQC Database\lcqc.sqlite'; $gotDb = "$($pj.default_path)" -replace '/', '\'
  Step 'User B: "Create in Documents" proposes the real Documents folder' ($gotDb -eq $wantDb) "proposed $gotDb; Documents $($wb.documents)"
  Step 'User B: database created in Documents; preferences.json in users\<SID>' ($pc.ok -and $pj.ok -and (("$($pj.prefs_file)" -replace '/', '\') -eq "$wantB\preferences.json") -and (Test-Path "$wantB\preferences.json")) "preferences $($pj.prefs_file); $($pj.errors -join '; ')"
  $ro = Invoke-AsUser $B 'probe' 'reopen'; $rj = Read-Probe $B 'reopen'
  Step 'User B: after a restart the database reopens from preferences.json' ($ro.ok -and $rj.ok) "source $($rj.resolved_source); state $($rj.db_state); uid $($rj.db_uid) (created $($pj.db_uid)); column found: $($rj.column_found); outbox entries: $($rj.outbox_entries); $($rj.errors -join '; ')"

  $C = New-TestUser $nameC 'c'
  $wc = Invoke-AsUser $C 'whoami'
  $i = Invoke-AsUser $C 'install'
  $ddC = Test-UserSelftest $C 'User C (second user, 8.3 off):'
  $wantC = Join-Path $env:ProgramData "LCQC\users\$($wc.sid)"
  Step "Second user '$nameC' gets a folder of its own" ($i.ok -and $ddC -eq $wantC -and $wc.sid -ne $wb.sid -and (Test-Path -LiteralPath $wantC)) "LCQC_DATA_DIR=$ddC"
  $utp.tryRead = $wantB
  Write-Utf8 (Join-Path $utRoot 'ut-params.json') ($utp | ConvertTo-Json)
  $tr = Invoke-AsUser $C 'tryread'
  Step "Second user cannot read the first user's folder" $tr.ok "listing ${wantB}: $($tr.list); its preferences.json: $($tr.read) $($tr.detail)"

  # 11. Uninstall keeps the database data -------------------------------------------------------------
  $u = Invoke-AsUser $A 'uninstall'
  Step 'User A: uninstall removes the app' $u.ok "exit $($u.exit), $($u.seconds) s $($u.detail)"
  $la = Join-Path $w.localappdata 'LCQC'
  $kept = (Test-Path "$la\preferences.json") -and @(Get-ChildItem "$la\outbox" -Directory -ErrorAction SilentlyContinue).Count -gt 0 -and
          (Test-Path (Join-Path $w.documents 'LCQC Database\lcqc.sqlite'))
  Step "User A: preferences.json, outbox and the database survive the uninstall" $kept "$la\{preferences.json, outbox}: $(Test-Path "$la\preferences.json"), $(Test-Path "$la\outbox"); desktop\ (logs) removed: $(-not (Test-Path "$la\desktop")); database in Documents: $(Test-Path (Join-Path $w.documents 'LCQC Database\lcqc.sqlite'))"
  $u = Invoke-AsUser $B 'uninstall'
  Step 'User B: uninstall removes the app' $u.ok "exit $($u.exit), $($u.seconds) s $($u.detail)"
  $kept = (Test-Path "$wantB\preferences.json") -and @(Get-ChildItem "$wantB\outbox" -Directory -ErrorAction SilentlyContinue).Count -gt 0 -and
          (Test-Path (Join-Path $wb.documents 'LCQC Database\lcqc.sqlite')) -and (Test-Path -LiteralPath $dbEnvPath)
  Step "User B: users\<SID> (preferences.json, outbox) and both databases survive the uninstall" $kept "$wantB\preferences.json: $(Test-Path "$wantB\preferences.json"); outbox: $(Test-Path "$wantB\outbox"); database in Documents: $(Test-Path (Join-Path $wb.documents 'LCQC Database\lcqc.sqlite')); LCQC_DB_PATH database: $(Test-Path -LiteralPath $dbEnvPath)"
  $u = Invoke-AsUser $C 'uninstall'
  Info 'User C: uninstall' "ok: $($u.ok)"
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

  if ($p.skipStandard) { Info 'Steps 3-8' 'skipped (-SkipStandard)' } else {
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
    Step 'Self-test (file import, processing, PDF report, database, 1.4.0 certificate and exports, every module)' ($rc -eq 0) "exit $rc, $(Secs $t0) s"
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
  }

  # 9-11. Other Windows users ------------------------------------------------------------------------
  if ($p.userTests) {
    try { Test-Users $setup }
    finally {
      Stop-Leftovers
      if (Test-Path $utRoot) {
        robocopy.exe $utRoot (Join-Path $out 'usertests') /E /XF *.exe /R:0 /W:0 /NFL /NDL /NJH /NJS /NP | Out-Null
      }
    }
  }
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
