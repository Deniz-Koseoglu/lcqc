; Inno Setup 6 script for the LCQC desktop app.
; Default: per-user install into %LOCALAPPDATA%\Programs\LCQC, no admin rights and no UAC prompt.
; IT / all users: "setup.exe /ALLUSERS" installs (elevated) into Program Files for every user of the PC.
; The user chooses the folder (first install only) and whether to create Start menu / desktop shortcuts.
; Normally compiled by desktop/build_desktop.R, which passes the defines below:
;   ISCC /DAppVersion=0.9.0 /DLongestRelPath=131 /DStageDir=...\stage\LCQC /DOutputDir=...
;        /DLauncherDir=...\desktop\launcher LCQC.iss
; and, to sign Setup and its uninstaller, also  /S<name>=<sign command using $f>  /DSignToolName=<name>.
; Saved as UTF-8 WITH BOM: without the BOM Inno would misread the Turkish/Russian texts in [CustomMessages].

#ifndef AppVersion
  #define AppVersion "0.0.0"
#endif
; Longest path inside the app folder, relative to it (build_desktop.R measures the staged app; the launcher
; gets the same number). The folder checks in [Code] refuse an install folder whose path would push it over
; Windows' 260-character limit. The fallback only serves hand-made test builds: a little above real bundles.
#ifndef LongestRelPath
  #define LongestRelPath 140
#endif
#ifndef StageDir
  #error StageDir must be defined (the staged app folder made by build_desktop.R)
#endif
#ifndef OutputDir
  #define OutputDir "."
#endif
#ifndef LauncherDir
  #define LauncherDir "..\launcher"
#endif

#define AppName "LCQC"
#define AppPublisher "Deniz Can Koseoglu"
#define AppURL "https://github.com/Deniz-Koseoglu/lcqc"
; Name of the self-test shortcut in each language. Defined here because [Code] needs all of them: it removes
; a self-test shortcut an earlier install created in another language (earlier versions: always English).
#define SelfTestEN AppName + " self-test"
#define SelfTestTR AppName + " sistem testi"
#define SelfTestRU AppName + " — самодиагностика"

[Setup]
; Keep this AppId forever: it is how new versions find (and upgrade) an existing installation.
AppId={{34F800DE-236A-4A7E-B67F-DD85145FCCC4}
AppName={#AppName}
AppVersion={#AppVersion}
AppVerName={#AppName} {#AppVersion}
AppPublisher={#AppPublisher}
AppPublisherURL={#AppURL}
AppSupportURL={#AppURL}/issues
AppUpdatesURL={#AppURL}
VersionInfoVersion={#AppVersion}
; Per-user by default (no UAC prompt). "commandline" lets IT pass /ALLUSERS (elevated, Program Files, every
; user of the PC) or /CURRENTUSER; ordinary users never see a choice. {autopf} is %LOCALAPPDATA%\Programs
; per user (where earlier versions installed) and Program Files for all users. The app folder may therefore
; be read-only: the launcher writes only to %LOCALAPPDATA%\LCQC\desktop, and the app only to R's temp
; folder, its per-PC database data folder (%LOCALAPPDATA%\LCQC, or %ProgramData%\LCQC\users\<SID>) and the
; folders the user saves reports, exports, method files and the database to.
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=commandline
DefaultDirName={autopf}\{#AppName}
; Folder page on a first install only ("auto"); an upgrade keeps the existing folder (UsePreviousAppDir).
; Browse appends the default folder's name, so picking D:\Apps installs into D:\Apps\LCQC. [Code]
; (InstallDirProblem) refuses a folder that already holds other files - the uninstaller deletes our R and app
; folders wholesale - a path too long for Windows, and, per user, a folder the user cannot write to:
; on the folder page, and again in PrepareToInstall for silent installs and /DIR=.
DisableDirPage=auto
AppendDefaultDirName=yes
; Inno's own "The folder already exists. Install anyway?" question comes BEFORE [Code]'s checks: it would ask
; about an empty or LCQC folder (both fine) and, answered "Yes", be followed by our refusal of a folder
; with other files. [Code] alone decides.
DirExistsWarning=no
DisableProgramGroupPage=yes
UsePreviousAppDir=yes
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
MinVersion=10.0
WizardStyle=modern
SetupIconFile={#LauncherDir}\LCQC.ico
UninstallDisplayIcon={app}\LCQC.exe
UninstallDisplayName={#AppName} {#AppVersion}
LicenseFile={#StageDir}\LICENSE.txt
OutputDir={#OutputDir}
OutputBaseFilename={#AppName}-{#AppVersion}-win64-setup
; ~400 MB of R + packages. lzma2/ultra (32 MB dictionary) needs ~0.4 GB RAM to compress and
; ~32 MB to install; ultra64 squeezes a little more but needs ~0.75 GB (x threads). One LZMA thread.
Compression=lzma2/ultra
SolidCompression=yes
LZMAUseSeparateProcess=yes
LZMANumBlockThreads=1
DiskSpanning=no
; Ask a running LCQC / self-test to close before files are replaced (the launcher holds these mutexes).
AppMutex=LCQC-desktop-launcher,LCQC-desktop-selftest
CloseApplications=yes
RestartApplications=no
; Only one Setup at a time (Global\: also across users/sessions), so two installers can never move the same
; folders aside or restore them over each other.
SetupMutex=LCQC-setup,Global\LCQC-setup
#ifdef SignToolName
; Code signing: build_desktop.R defines the tool's command line with /S<name>=... . Signs Setup and the
; uninstaller.
SignTool={#SignToolName}
SignedUninstaller=yes
#endif

[Languages]
Name: "english"; MessagesFile: "compiler:Default.isl"
Name: "turkish"; MessagesFile: "compiler:Languages\Turkish.isl"
Name: "russian"; MessagesFile: "compiler:Languages\Russian.isl"

[CustomMessages]
english.AppComment=Chromatographic peak analysis and HPLC column quality control
turkish.AppComment=Kromatografik pik analizi ve HPLC kolon kalite kontrolü
russian.AppComment=Анализ хроматографических пиков и контроль качества колонок ВЭЖХ
english.SelfTestShortcut={#SelfTestEN}
turkish.SelfTestShortcut={#SelfTestTR}
russian.SelfTestShortcut={#SelfTestRU}
english.SelfTestComment=Check that LCQC works on this PC
turkish.SelfTestComment=LCQC'nin bu bilgisayarda düzgün çalışıp çalışmadığını kontrol eder
russian.SelfTestComment=Проверить, работает ли LCQC на этом компьютере
english.CreateStartMenuShortcut=Create a &Start menu shortcut
turkish.CreateStartMenuShortcut=&Başlat menüsü kısayolu oluştur
russian.CreateStartMenuShortcut=Создать ярлык в меню «&Пуск»
english.TaskbarTip=Tip: to keep LCQC on the taskbar, start it, right-click its taskbar button and choose "Pin to taskbar".
turkish.TaskbarTip=İpucu: LCQC'yi görev çubuğunda tutmak için programı başlatın, görev çubuğu düğmesine sağ tıklayın ve "Görev çubuğuna sabitle"yi seçin.
russian.TaskbarTip=Совет: чтобы закрепить LCQC на панели задач, запустите программу, щёлкните правой кнопкой мыши её кнопку на панели задач и выберите «Закрепить на панели задач».
english.FolderNotOurs=LCQC must be installed into its own folder. The folder %1 already contains other files. Please choose an empty or new folder.
turkish.FolderNotOurs=LCQC kendi klasörüne kurulmalıdır. %1 klasöründe zaten başka dosyalar var. Lütfen boş ya da yeni bir klasör seçin.
russian.FolderNotOurs=LCQC нужно устанавливать в отдельную папку. Папка %1 уже содержит другие файлы. Выберите пустую или новую папку.
english.PathTooLong=This folder path is too long for LCQC. Please choose a shorter path, for example C:\LCQC.
turkish.PathTooLong=Bu klasör yolu LCQC için çok uzun. Lütfen daha kısa bir yol seçin, örneğin C:\LCQC.
russian.PathTooLong=Путь к этой папке слишком длинный для LCQC. Выберите более короткий путь, например C:\LCQC.
english.NoWriteAccess=You do not have permission to install into this folder. Choose a folder inside your user profile (the default is fine), or ask your IT department to install LCQC for all users.
turkish.NoWriteAccess=Bu klasöre kurulum yapma izniniz yok. Kullanıcı profilinizin içinde bir klasör seçin (varsayılan klasör uygundur) ya da LCQC'yi tüm kullanıcılar için kurması için BT departmanınıza başvurun.
russian.NoWriteAccess=У вас нет прав на установку в эту папку. Выберите папку в своём профиле пользователя (папка по умолчанию подойдёт) или попросите ИТ-отдел установить LCQC для всех пользователей.
english.StillRunning=LCQC (or part of it) is still running. Please close LCQC and try again.
turkish.StillRunning=LCQC (veya bir bileşeni) hâlâ çalışıyor. Lütfen LCQC'yi kapatıp yeniden deneyin.
russian.StillRunning=LCQC (или его часть) всё ещё работает. Закройте LCQC и повторите попытку.
english.OldWindows=LCQC is made for Windows 11 and Windows 10 version 1903 (May 2019 Update) or later. This PC has an older version of Windows 10, on which LCQC may show or read some characters wrongly (for example in file names, or Russian and Turkish text).%n%nDo you want to install LCQC anyway?
turkish.OldWindows=LCQC, Windows 11 ve Windows 10 sürüm 1903 (Mayıs 2019 Güncelleştirmesi) veya üzeri için tasarlanmıştır. Bu bilgisayarda daha eski bir Windows 10 sürümü var; bu sürümde LCQC bazı karakterleri (örneğin dosya adlarında ya da Rusça ve Türkçe metinlerde) yanlış gösterebilir veya okuyabilir.%n%nLCQC'yi yine de yüklemek istiyor musunuz?
russian.OldWindows=LCQC рассчитан на Windows 11 и Windows 10 версии 1903 (обновление за май 2019 г.) или новее. На этом компьютере установлена более старая версия Windows 10, в которой LCQC может неправильно отображать или читать некоторые символы (например, в именах файлов или в тексте на русском и турецком языках).%n%nВсё равно установить LCQC?
english.NewerInstalled=LCQC %1 is already installed. This setup contains an older version (%2).%n%nDo you want to replace the installed version with the older one?
turkish.NewerInstalled=LCQC %1 zaten yüklü. Bu kurulum yardımcısı daha eski bir sürüm (%2) içeriyor.%n%nYüklü sürümü bu eski sürümle değiştirmek istiyor musunuz?
russian.NewerInstalled=Уже установлен LCQC %1. Эта программа установки содержит более старую версию (%2).%n%nЗаменить установленную версию более старой?

[Tasks]
; Both checked by default. An upgrade offers the previous installation's choices (UsePreviousTasks); a task
; that installation did not have keeps its default - earlier versions always made the Start menu shortcuts.
; Inno only ever adds shortcuts, so unticking one on an upgrade is handled in [Code] (RemoveUnwantedShortcuts).
; No taskbar option: Windows lets only the user pin programs (the Finished page says how).
Name: "startmenuicon"; Description: "{cm:CreateStartMenuShortcut}"; GroupDescription: "{cm:AdditionalIcons}"
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"

; Upgrades: the previous version's R / app trees and program files are moved aside before the new
; files are copied and deleted afterwards (see [Code]), so no stale package files survive - and a
; cancelled/failed upgrade puts them back. (Not [InstallDelete]: that deletion cannot be rolled back.)

[Files]
Source: "{#StageDir}\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs

[Icons]
Name: "{autoprograms}\{#AppName}"; Filename: "{app}\LCQC.exe"; WorkingDir: "{app}"; Comment: "{cm:AppComment}"; Tasks: startmenuicon
Name: "{autoprograms}\{cm:SelfTestShortcut}"; Filename: "{app}\LCQC.exe"; Parameters: "--selftest"; WorkingDir: "{app}"; Comment: "{cm:SelfTestComment}"; Tasks: startmenuicon
Name: "{autodesktop}\{#AppName}"; Filename: "{app}\LCQC.exe"; WorkingDir: "{app}"; Tasks: desktopicon

[Run]
; Started through Explorer, i.e. as the normal user and not as a child of Setup: it then neither inherits
; Setup's process mitigations nor admin rights if someone ran the installer "as administrator".
Filename: "{win}\explorer.exe"; Parameters: """{app}\LCQC.exe"""; Description: "{cm:LaunchProgram,{#AppName}}"; Flags: nowait postinstall skipifsilent

[UninstallDelete]
; Our own subtrees (also any file R created inside them) - never "{app}" itself, so nothing outside the
; app's own folders can be touched - plus whatever a failed clean-up left of an older version (*.old) and
; the launcher's runtime data (logs, port file, the app window's browser profile). The user's reports,
; exports and method files are wherever the user saved them, and are kept.
; The then-empty {app} folder is removed by the uninstaller (if Setup created it: an empty folder the user
; chose that already existed is left in place).
Type: filesandordirs; Name: "{app}\R"
Type: filesandordirs; Name: "{app}\app"
Type: filesandordirs; Name: "{app}\R.old"
Type: filesandordirs; Name: "{app}\app.old"
Type: files; Name: "{app}\LCQC.exe.old"
Type: files; Name: "{app}\*.dll.old"
Type: files; Name: "{app}\LICENSE.txt.old"
Type: files; Name: "{app}\README.txt.old"
Type: files; Name: "{app}\THIRD-PARTY-NOTICES.txt.old"
; Per-user installs only: an all-users uninstall runs as an administrator, whose {localappdata} is not the
; app users' folder (each user's own data folder is left alone then).
; Never anything of the database: the database folders (lcqc.sqlite, lcqc-archive, lcqc-backups, wherever the user
; put them), the per-PC database preferences and outbox in {localappdata}\LCQC (dirifempty keeps that folder when
; they exist) and %ProgramData%\LCQC (users\<SID>, tmp\<SID>) all survive an uninstall.
Type: filesandordirs; Name: "{localappdata}\LCQC\desktop"; Check: not IsAdminInstallMode
Type: dirifempty; Name: "{localappdata}\LCQC"; Check: not IsAdminInstallMode

[Code]
// Upgrade safety. PrepareToInstall renames every part of the previous version that the new files replace
// (the R / app trees and the program files in the folder itself) to <name>.old - an instant
// same-drive rename. They are deleted once the new version is completely installed, and renamed back if
// the installation is cancelled or fails, so a broken upgrade never leaves the user without a working
// LCQC. Renaming first also detects an LCQC that is still running: Windows refuses to rename a
// folder while a file inside it is held open (e.g. the DLLs a running LCQC's R keeps open),
// and then nothing is changed at all. A folder that could not be renamed is never deleted.
var
  MovedAside: TArrayOfString;   // names (relative to {app}) this Setup renamed to <name>.old, in order
  WasUpgrade: Boolean;          // {app} held an LCQC installation when PrepareToInstall ran
  InstallDone: Boolean;
  PrevTasks: String;            // ',task1,task2,' - the tasks the installed version was set up with
  TaskbarTipShown: Boolean;

procedure AddString(var A: TArrayOfString; const S: String);
var
  N: Integer;
begin
  N := GetArrayLength(A);
  SetArrayLength(A, N + 1);
  A[N] := S;
end;

function AppPath(const Name: String): String;
begin
  Result := ExpandConstant('{app}') + '\' + Name;
end;

// Deletes a file or a whole folder; True when nothing is left at that path.
function RemoveItem(const P: String): Boolean;
begin
  if DirExists(P) then
    DelTree(P, True, True, True)
  else if FileExists(P) then
    DeleteFile(P);
  Result := (not DirExists(P)) and (not FileExists(P));
end;

// The parts of an installation that a new version replaces as a whole (besides the *.dll files in {app}).
function ReplacedItems(): TArrayOfString;
begin
  AddString(Result, 'R');
  AddString(Result, 'app');
  AddString(Result, 'LCQC.exe');
  AddString(Result, 'LICENSE.txt');
  AddString(Result, 'README.txt');
  AddString(Result, 'THIRD-PARTY-NOTICES.txt');
end;

// LCQC.exe + app\launch.R mark a folder as an LCQC installation. The *.old forms count too, so a
// Setup that was killed half-way through moving the old version aside cannot lock the user out.
function IsLcqcDir(const Dir: String): Boolean;
var
  D: String;
begin
  D := AddBackslash(Dir);
  Result := (FileExists(D + 'LCQC.exe') or FileExists(D + 'LCQC.exe.old')) and
            (FileExists(D + 'app\launch.R') or FileExists(D + 'app.old\launch.R'));
end;

function IsLcqcFolder(): Boolean;
begin
  Result := IsLcqcDir(ExpandConstant('{app}'));
end;

// True if Dir holds any file or folder. A folder that exists but cannot be listed counts as not empty: what
// is in it is unknown, so it must not become our install folder.
function DirHasEntries(const Dir: String): Boolean;
var
  FR: TFindRec;
begin
  Result := True;
  if not FindFirst(AddBackslash(Dir) + '*', FR) then Exit;
  Result := False;
  try
    repeat
      Result := (FR.Name <> '.') and (FR.Name <> '..');
    until Result or not FindNext(FR);
  finally
    FindClose(FR);
  end;
end;

// Per-user installs run without admin rights, so Setup can write only where the user can. Tried for real in
// the deepest folder of Dir that exists: create a folder there and a file inside it - as the installation
// will - and remove both. (Testing with a file alone would be wrong: ordinary users may not create files
// directly in C:\, but may create a folder such as C:\LCQC, and then write inside it.)
function CanInstallUnder(const Dir: String): Boolean;
var
  Base, Parent, T: String;
begin
  Result := False;
  Base := Dir;
  while not DirExists(Base) do begin
    Parent := ExtractFileDir(Base);
    if (Parent = '') or (Parent = Base) then Exit;   // not even the drive exists
    Base := Parent;
  end;
  T := AddBackslash(Base) + '~LCQC-setup-test-' + GetDateTimeString('yyyymmddhhnnss', #0, #0) + '-' +
       IntToStr(Random(1000000));
  if CreateDir(T) then begin
    Result := SaveStringToFile(T + '\write-test.tmp', 'LCQC setup', False);
    DeleteFile(T + '\write-test.tmp');
    RemoveDir(T);
  end;
  if not Result then Log('No write access under ' + Base);
end;

// Why LCQC cannot be installed into Dir ('' if it can). Checked on the folder page and again by
// PrepareToInstall, which also covers silent installs and /DIR= (they never show the folder page).
function InstallDirProblem(const Dir: String): String;
begin
  Result := '';
  // R and its packages are not long-path aware: past Windows' 260-character limit files cannot be opened, and
  // the launcher refuses to start (it uses the same LongestRelPath). +4: an upgrade renames the old R / app
  // trees to *.old before it deletes them, so their paths are 4 characters longer then - and a *.old
  // left behind because a file could not be deleted would block every later upgrade.
  if Length(Dir) + 1 + {#LongestRelPath} + Length('.old') > 259 then begin
    Log(Format('Folder path too long: %d + 1 + longest relative path {#LongestRelPath} + 4 > 259', [Length(Dir)]));
    Result := CustomMessage('PathTooLong');
  end
  // Never someone else's files: the uninstaller deletes our R and app folders wholesale (and an upgrade
  // moves aside anything with the names of our files).
  else if DirExists(Dir) and (not IsLcqcDir(Dir)) and DirHasEntries(Dir) then begin
    Log('Folder is not empty and holds no LCQC: ' + Dir);
    Result := FmtMessage(CustomMessage('FolderNotOurs'), [Dir]);
  end
  // All-users installs run as an administrator.
  else if (not IsAdminInstallMode()) and (not CanInstallUnder(Dir)) then
    Result := CustomMessage('NoWriteAccess');
end;

// The folder page: refuse a bad choice right there, so the user can pick another folder. (Silent installs are
// left to PrepareToInstall, which ends Setup with exit code 7 and the reason in the log instead of a message
// box that nobody may be there to answer.)
function NextButtonClick(CurPageID: Integer): Boolean;
var
  Problem: String;
begin
  Result := True;
  if (CurPageID <> wpSelectDir) or WizardSilent() then Exit;
  Problem := InstallDirProblem(WizardDirValue());
  if Problem <> '' then begin
    MsgBox(Problem, mbError, MB_OK);
    Result := False;
  end;
end;

// Puts back everything this Setup moved aside, last first. Whatever stands in the way (new files that a
// cancelled or failed installation left behind) is removed first.
procedure RestoreMovedAside();
var
  i: Integer;
  P: String;
begin
  for i := GetArrayLength(MovedAside) - 1 downto 0 do begin
    P := AppPath(MovedAside[i]);
    RemoveItem(P);
    if RenameFile(P + '.old', P) then
      Log('Restored ' + P)
    else
      Log('Could not restore ' + P + ' from ' + P + '.old');
  end;
  SetArrayLength(MovedAside, 0);
end;

// Renames the previous version's parts to <name>.old: all or nothing. On the first failure the renames
// done so far are undone and False is returned.
function TryMoveOldVersionAside(): Boolean;
var
  Items: TArrayOfString;
  FR: TFindRec;
  i: Integer;
  P: String;
begin
  Items := ReplacedItems();
  // The launcher's DLLs (WebView2) - and any other DLL an earlier version put there.
  if FindFirst(AppPath('*.dll'), FR) then begin
    try
      repeat
        if ((FR.Attributes and FILE_ATTRIBUTE_DIRECTORY) = 0) and
           (Lowercase(ExtractFileExt(FR.Name)) = '.dll') then
          AddString(Items, FR.Name);
      until not FindNext(FR);
    finally
      FindClose(FR);
    end;
  end;
  Result := True;
  for i := 0 to GetArrayLength(Items) - 1 do begin
    P := AppPath(Items[i]);
    if (not DirExists(P)) and (not FileExists(P)) then Continue;
    // A *.old left by an earlier, interrupted Setup is in the way; P is the more recent copy. (If it cannot
    // be removed, the rename below fails and everything is put back.)
    RemoveItem(P + '.old');
    if RenameFile(P, P + '.old') then begin
      AddString(MovedAside, Items[i]);
      Log('Moved aside: ' + P);
    end else begin
      Log('Could not rename ' + P + ' (in use?); undoing the renames done so far');
      RestoreMovedAside();
      Result := False;
      Exit;
    end;
  end;
end;

// Called before any file is copied; a non-empty result stops Setup with that message (exit code 7 when
// silent).
function PrepareToInstall(var NeedsRestart: Boolean): String;
var
  Attempt: Integer;
begin
  // The folder page's checks, for installs that skipped it: silent ones, /DIR= (e.g. pointing at a folder
  // with the user's own files), and upgrades.
  Result := InstallDirProblem(ExpandConstant('{app}'));
  if Result <> '' then begin
    Log('Refusing to install into ' + ExpandConstant('{app}'));
    Exit;
  end;
  WasUpgrade := IsLcqcFolder();
  if not WasUpgrade then Exit;   // new or empty folder: nothing to move aside
  // Upgrade. An LCQC that was closed just now may need a few seconds until R has
  // exited, so retry briefly before asking the user.
  for Attempt := 1 to 5 do begin
    if TryMoveOldVersionAside() then Exit;
    if Attempt < 5 then Sleep(1000);
  end;
  Result := CustomMessage('StillRunning');
end;

// The self-test shortcut's name is localised: remove one that an earlier install created in another
// language (earlier versions always used the English name), so the Start menu does not show two. With
// AllLanguages the current language's one goes too (the Start menu shortcuts were unticked).
procedure RemoveSelfTestShortcut(const Name: String; const AllLanguages: Boolean);
begin
  if AllLanguages or (Name <> CustomMessage('SelfTestShortcut')) then
    DeleteFile(ExpandConstant('{autoprograms}') + '\' + Name + '.lnk');
end;

function PreviousTaskSelected(const Name: String): Boolean;
begin
  Result := Pos(',' + Lowercase(Name) + ',', PrevTasks) > 0;
end;

// Shortcuts are tasks the user may untick on an upgrade too, but Inno never removes a shortcut an earlier
// installation created. Done here, after a successful installation, so a cancelled upgrade keeps them.
procedure RemoveUnwantedShortcuts();
var
  NoStartMenu: Boolean;
begin
  NoStartMenu := not WizardIsTaskSelected('startmenuicon');
  // Our own names, which earlier versions always created: removed whenever the task is unticked.
  if NoStartMenu then
    DeleteFile(ExpandConstant('{autoprograms}\{#AppName}.lnk'));
  RemoveSelfTestShortcut('{#SelfTestEN}', NoStartMenu);
  RemoveSelfTestShortcut('{#SelfTestTR}', NoStartMenu);
  RemoveSelfTestShortcut('{#SelfTestRU}', NoStartMenu);
  // Desktop: only if the previous installation made it. A "LCQC" shortcut the user made (e.g. dragged
  // there from the Start menu) stays.
  if (not WizardIsTaskSelected('desktopicon')) and PreviousTaskSelected('desktopicon') then
    DeleteFile(ExpandConstant('{autodesktop}\{#AppName}.lnk'));
end;

procedure CurStepChanged(CurStep: TSetupStep);
var
  Items: TArrayOfString;
  i: Integer;
begin
  if CurStep = ssPostInstall then begin
    InstallDone := True;
    if WasUpgrade then begin
      // Delete the old version (and leftovers of an interrupted earlier Setup). Anything still in use stays
      // as *.old until the next update or the uninstaller removes it.
      Items := ReplacedItems();
      for i := 0 to GetArrayLength(Items) - 1 do
        if not RemoveItem(AppPath(Items[i] + '.old')) then
          Log('Could not delete ' + AppPath(Items[i] + '.old') + ' (in use?)');
      DelTree(AppPath('*.dll.old'), False, True, False);
    end;
    RemoveUnwantedShortcuts();
  end;
end;

// Windows lets only the user pin a program to the taskbar (installers cannot), so the last page says how.
// The tip goes before "Click Finish to exit Setup."; the "Launch LCQC" box below the text then moves
// down, as in Inno's own TWizardForm.ChangeFinishedLabel - it was placed for the shorter text.
procedure CurPageChanged(CurPageID: Integer);
var
  S: String;
  Y: Integer;
begin
  if (CurPageID <> wpFinished) or TaskbarTipShown then Exit;
  TaskbarTipShown := True;
  S := WizardForm.FinishedLabel.Caption;
  if StringChangeEx(S, SetupMessage(msgClickFinish),
                    CustomMessage('TaskbarTip') + #13#10#13#10 + SetupMessage(msgClickFinish), True) = 0 then
    S := S + #13#10 + CustomMessage('TaskbarTip') + #13#10;
  WizardForm.FinishedLabel.Caption := S;
  WizardForm.AdjustLabelHeight(WizardForm.FinishedLabel);
  Y := WizardForm.FinishedLabel.Top + WizardForm.FinishedLabel.Height;
  WizardForm.IncTopDecHeight(WizardForm.RunList, Y - WizardForm.YesRadio.Top);
  WizardForm.YesRadio.Top := Y;
  WizardForm.NoRadio.Top := Y + ScaleY(22);
end;

procedure DeinitializeSetup();
begin
  // Cancelled or failed after the old version was moved aside: Setup has already rolled back the new
  // files; remove any remains and restore the previous version.
  if not InstallDone then RestoreMovedAside();
end;

// Numeric part at the start of a version string, which is then consumed up to and including the next '.'
// ('0.10.2' gives 0, 10, 2). Anything else (e.g. a '-beta' suffix) ends the string.
function TakeVersionPart(var S: String): Integer;
var
  i: Integer;
begin
  i := 1;
  while i <= Length(S) do begin
    if (S[i] < '0') or (S[i] > '9') then Break;
    i := i + 1;
  end;
  Result := StrToIntDef(Copy(S, 1, i - 1), 0);
  if (i <= Length(S)) and (Copy(S, i, 1) = '.') then
    S := Copy(S, i + 1, Length(S))
  else
    S := '';
end;

// Dotted numeric version compare: 1 if A is newer than B, -1 if older, 0 if equal.
function CompareVersionStrings(const A, B: String): Integer;
var
  SA, SB: String;
  PA, PB: Integer;
begin
  SA := A;
  SB := B;
  Result := 0;
  while (Result = 0) and ((SA <> '') or (SB <> '')) do begin
    PA := TakeVersionPart(SA);
    PB := TakeVersionPart(SB);
    if PA > PB then
      Result := 1
    else if PA < PB then
      Result := -1;
  end;
end;

// Installing an older version over a newer one is almost always a mistake (an old download): ask first.
// Silent installs (IT deployments) proceed without asking.
function InitializeSetup(): Boolean;
var
  Installed, Key, Tasks: String;
  Win: TWindowsVersion;
begin
  Result := True;
  // R uses UTF-8 only from Windows 10 version 1903 (build 18362) on. Older builds (e.g. LTSC 2019 on lab PCs)
  // still run LCQC, so warn and let the user decide; silent installs go on.
  GetWindowsVersionEx(Win);
  if (Win.Major = 10) and (Win.Build < 18362) then begin
    Log(Format('Windows 10 build %d is older than 18362 (version 1903): R does not use UTF-8 there', [Win.Build]));
    if not WizardSilent() then
      if SuppressibleMsgBox(CustomMessage('OldWindows'), mbConfirmation, MB_YESNO, IDYES) <> IDYES then begin
        Result := False;
        exit;
      end;
  end;
  // Inno's uninstall key of this AppId, for the current install mode (HKCU per user, HKLM for all users).
  Key := 'Software\Microsoft\Windows\CurrentVersion\Uninstall\' + ExpandConstant('{#SetupSetting("AppId")}') + '_is1';
  // Read now: the installation rewrites it before RemoveUnwantedShortcuts runs.
  if RegQueryStringValue(HKA, Key, 'Inno Setup: Selected Tasks', Tasks) then
    PrevTasks := ',' + Lowercase(Tasks) + ',';
  if RegQueryStringValue(HKA, Key, 'DisplayVersion', Installed) and
     (CompareVersionStrings(Installed, '{#AppVersion}') > 0) then begin
    Log('Installed version ' + Installed + ' is newer than this setup ({#AppVersion})');
    if not WizardSilent() then
      Result := MsgBox(FmtMessage(CustomMessage('NewerInstalled'), [Installed, '{#AppVersion}']),
                       mbConfirmation, MB_YESNO or MB_DEFBUTTON2) = IDYES;
  end;
end;
