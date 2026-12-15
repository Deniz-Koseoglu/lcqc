// The running app's user interface (normal mode): the app window (WebView2) or, when that is not available, the
// browser + tray icon; start-up, error recovery, quitting, update notices and the extra menu items.
// Everything here runs on the UI thread; events from R (stderr lines, exit) and background work are posted to it.
// C# 5 only (see LCQC-launcher.cs).

using System;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Threading;
using System.Windows.Forms;

namespace LcqcDesktop
{
    internal sealed class AppHost : ApplicationContext
    {
        // A second LCQC.exe sets this (auto-reset) event to bring our window to the front (see Launcher.SecondInstance).
        internal const string ActivateEventName = "Local\\LCQC-desktop-activate";

        readonly Control invoker;          // marshals posts from other threads onto the UI thread
        readonly UserSettings settings;
        AppWindow window;                  // webview mode
        SplashForm splash;                 // browser mode, while R starts
        NotifyIcon tray;                   // browser mode, once the app is up
        MenuItem trayAutoItem;
        ChoiceDialog problemDialog;        // session error / page failure (never stacked)
        bool problemIsUnresponsive;        // ... and it is the "not responding" one (closes itself when the page answers)
        bool pageUnresponsive;             // the page stopped responding and has not answered since
        ChoiceDialog infoDialog;           // about / manual update result
        System.Windows.Forms.Timer updateTimer;
        System.Windows.Forms.Timer askAgainTimer;      // "Wait" chosen: ask again if the page is still not responding
        System.Windows.Forms.Timer connectionTimer;    // the last session closed: check the page soon after
        EventWaitHandle activateEvent;
        RegisteredWaitHandle activateWait;
        bool ready, exiting, fatal, manualCheckRunning;   // fatal: a final error message is being shown
        string balloonUrl, barUrl, barVersion;
        int exitCode;

        public int ExitCode { get { return exitCode; } }

        // Nothing new may start once we are quitting, exiting or showing a final error.
        bool Closing { get { return exiting || fatal || Launcher.Quitting; } }

        public AppHost(bool useWebView, UserSettings settings)
        {
            this.settings = settings;
            invoker = new Control();
            GC.KeepAlive(invoker.Handle);   // create the handle now, on this (the UI) thread

            StartActivationListener();
            if (!useWebView || !TryOpenWindow()) ShowSplash();

            Launcher.SessionErrorHandler = delegate(string msg) { Post(delegate { OnSessionError(msg); }); };
            Launcher.RExitedHandler = delegate { Post(OnRExited); };
            Launcher.SessionCountHandler = delegate(int n, bool opened) { Post(delegate { OnSessionCount(n, opened); }); };
            Thread t = new Thread(StartupWorker);
            t.IsBackground = true;
            t.Start();
        }

        internal void Post(MethodInvoker a)
        {
            try { if (!invoker.IsDisposed && invoker.IsHandleCreated) invoker.BeginInvoke(a); }
            catch (Exception ex) { Launcher.Log("Post: " + ex.Message); }
        }

        // ---------------------------------------------------------------- start-up
        bool TryOpenWindow()
        {
            AppWindow w = null;
            try
            {
                w = new AppWindow(Launcher.Port, Path.Combine(Launcher.DataDir, "webview"), settings, false);
                w.WebViewFailed += OnWebViewFailed;
                w.PageFailed += OnPageFailed;
                w.PageUnresponsive += OnPageUnresponsive;
                w.PageResponsive += OnPageResponsive;
                w.CloseRequested += OnWindowCloseRequested;
                w.MenuCommand += OnMenuCommand;
                w.UpdateDownload += delegate { Launcher.OpenExternal(barUrl); };
                w.UpdateDismissed += delegate
                {
                    settings.DismissedVersion = barVersion ?? "";
                    settings.Save();
                    Launcher.Log("Update notice for " + barVersion + " dismissed.");
                };
                window = w;
                w.Show();
                Launcher.SetUiMode("webview");
                Launcher.WritePortFile("webview");
                Launcher.Log("App window opened (WebView2).");
                return true;
            }
            catch (Exception ex)
            {
                // Typically the WebView2 SDK DLLs are missing/broken (the JIT fails on first use of AppWindow).
                Launcher.Log("Could not open the app window (" + ex.GetType().Name + ": " + ex.Message + "); using the web browser instead.");
                window = null;
                if (w != null) { try { w.CloseForExit(); w.Dispose(); } catch { } }
                Launcher.SetUiMode("browser");
                return false;
            }
        }

        void ShowSplash()
        {
            SplashForm s = new SplashForm();
            s.FormClosing += delegate(object o, FormClosingEventArgs e)
            {
                if (splash != o || exiting) return;   // closed by us
                splash = null;
                BeginQuit("start-up window closed by the user");
            };
            s.SessionEnding += delegate { if (splash == s && !exiting) OnWindowCloseRequested(true); };
            splash = s;
            s.Show();
        }

        void CloseSplash()
        {
            SplashForm s = splash;
            splash = null;
            if (s != null) { try { s.Close(); s.Dispose(); } catch { } }
        }

        void StartupWorker()
        {
            bool up = false;
            string err = null;
            try
            {
                Launcher.StartR();
                up = Launcher.WaitForApp(delegate(string st) { Post(delegate { SetStartStatus(st); }); });
            }
            catch (Exception ex) { err = ex.Message; Launcher.Log("Start-up failed: " + ex); }
            Post(delegate { if (up) OnAppReady(); else OnStartFailed(err); });
        }

        void SetStartStatus(string st)
        {
            if (ready || exiting) return;
            if (window != null) window.SetLoadingStatus(st);
            else if (splash != null) splash.SetStatus(st);
        }

        void OnAppReady()
        {
            if (Closing) return;
            ready = true;
            Launcher.Log("App is up at " + Launcher.PublicUrl);
            if (window != null) window.NavigateToApp(Launcher.AppUrl);
            else EnterBrowserMode();
            ScheduleAutoUpdateCheck();
        }

        void EnterBrowserMode()
        {
            CloseSplash();
            Launcher.WritePortFile("browser");
            Launcher.OpenUi(Launcher.Port, Launcher.Token);
            ShowTray();
        }

        void OnStartFailed(string err)
        {
            if (Closing) return;   // the user cancelled: the quit sequence finishes the exit
            bool exited = Launcher.RHasExited;
            if (err == null) Launcher.Log(exited ? "R exited before the app came up (exit code " + Launcher.RExitCodeText + ")." : "Timed out waiting for the app.");
            Launcher.KillR();
            string msg = err != null
                ? Tr.F("LCQC could not start:\n\n{0}\n\nLog file:\n{1}", err, Launcher.LogFile)
                : (exited ? Tr.T("LCQC did not start (the R engine stopped unexpectedly).") : Tr.T("LCQC did not start in time.")) +
                  "\n\n" + Tr.F("Last lines of the log:\n\n{0}\n\nFull log:\n{1}", Launcher.LogTail(12), Launcher.LogFile);
            ShowFatal(msg);
            exitCode = 1;
            ExitAll();
        }

        // The last word before exiting (start-up failure, R crash). Shown over the app window when there is one, so
        // it comes up in front of it. Meanwhile a new launch brings this message to the front (the activation
        // listener stays; OnActivateRequest) and then exits, instead of waiting for us.
        void ShowFatal(string msg)
        {
            fatal = true;
            Launcher.DeletePortFile();
            CloseDialogs();
            if (splash != null) splash.Hide();
            if (tray != null) tray.Visible = false;
            AppWindow w = window != null && !window.IsDisposed && window.Visible ? window : null;
            if (w != null)
            {
                // SW_RESTORE brings a minimised window back as it was (maximised, too); WindowState = Normal would not.
                if (w.WindowState == FormWindowState.Minimized) Native.ShowWindow(w.Handle, Native.SW_RESTORE);
                Native.Flash(w.Handle);   // Windows will not bring a background app to the front by itself
                MessageBox.Show(w, msg, "LCQC", MessageBoxButtons.OK, MessageBoxIcon.Error);
            }
            else MessageBox.Show(msg, "LCQC", MessageBoxButtons.OK, MessageBoxIcon.Error);
        }

        // ---------------------------------------------------------------- WebView2 problems -> browser
        void OnWebViewFailed(string reason)
        {
            if (Closing || window == null) return;
            Launcher.Log("Falling back to the web browser.");
            AppWindow w = window;
            window = null;
            try { w.CloseForExit(); w.Dispose(); } catch { }
            Launcher.SetUiMode("browser");
            if (ready) EnterBrowserMode();
            else { Launcher.DeletePortFile(); ShowSplash(); }   // browser mode publishes port.txt once the app is up
        }

        void OnPageFailed(bool browserProcess)
        {
            if (Closing || !ready) return;
            pageUnresponsive = false;
            StopTimer(ref askAgainTimer);
            if (problemIsUnresponsive) CloseProblemDialog();   // the page has gone now: say that instead
            ShowProblem(Tr.T("The LCQC window stopped working. Reload it to continue; your inputs on this page may need to be entered again."),
                        null, browserProcess, false);
        }

        // ---------------------------------------------------------------- page not responding
        // Usually the page is only busy (a plot of a long run can take a while to draw) and comes back by itself, with
        // nothing lost. So "Wait" comes first and is the default; Reload and Quit would discard the analysis.
        void OnPageUnresponsive()
        {
            if (Closing || !ready) return;
            pageUnresponsive = true;
            if (askAgainTimer != null) return;   // "Wait" was chosen: ask again when its time is up
            AskAboutUnresponsivePage();
        }

        void AskAboutUnresponsivePage()
        {
            if (Closing || !pageUnresponsive) return;
            ShowProblem(Tr.T("The LCQC window is not responding. It may still be busy, for example drawing a large plot. Click Wait to give it more time; nothing is lost. Reload and Quit discard the data on this page."),
                        null, false, true);
        }

        void OnPageWait()
        {
            Launcher.Log("The user chose to wait for the page.");
            StopTimer(ref askAgainTimer);
            System.Windows.Forms.Timer t = new System.Windows.Forms.Timer();
            t.Interval = 30000;
            t.Tick += delegate { StopTimer(ref askAgainTimer); AskAboutUnresponsivePage(); };
            askAgainTimer = t;
            t.Start();
        }

        void OnPageResponsive()
        {
            pageUnresponsive = false;
            StopTimer(ref askAgainTimer);
            if (problemIsUnresponsive) CloseProblemDialog();
        }

        // ---------------------------------------------------------------- errors reported by R
        void OnSessionError(string msg)
        {
            if (Closing || !ready) return;
            ShowProblem(Tr.T("LCQC ran into an error and the page lost its connection to the calculation engine. Your inputs on this page may need to be entered again."),
                        string.IsNullOrEmpty(msg) ? null : Tr.F("Details: {0}", msg), false, false);
        }

        // The app window's session ended without an app error (e.g. the connection broke): Shiny then only greys the
        // page, with no message and no button. If no new session opens soon (a reload does that within a second or two)
        // and the page shows the grey overlay, offer the usual Reload / Show log file / Quit.
        void OnSessionCount(int open, bool opened)
        {
            if (opened || open > 0) { StopTimer(ref connectionTimer); return; }
            if (Closing || !ready || window == null) return;
            StopTimer(ref connectionTimer);
            System.Windows.Forms.Timer t = new System.Windows.Forms.Timer();
            t.Interval = 3000;
            t.Tick += delegate { StopTimer(ref connectionTimer); CheckLostConnection(); };
            connectionTimer = t;
            t.Start();
        }

        async void CheckLostConnection()
        {
            AppWindow w = window;
            if (Closing || w == null || Launcher.OpenSessions > 0) return;
            bool? grey = await w.PageShowsDisconnected();
            if (grey != true || Closing || window != w || Launcher.OpenSessions > 0) return;
            if (problemDialog != null && !problemDialog.IsDisposed) return;   // e.g. the app error that closed the session
            Launcher.Log("The page lost its connection to R without an app error; offering a reload.");
            ShowProblem(Tr.T("The LCQC window lost its connection to the calculation engine. Reload it to continue; your inputs on this page may need to be entered again."),
                        null, false, false);
        }

        static void StopTimer(ref System.Windows.Forms.Timer t)
        {
            if (t == null) return;
            t.Stop();
            t.Dispose();
            t = null;
        }

        void ShowProblem(string message, string detail, bool recreateWebView, bool offerWait)
        {
            if (problemDialog != null && !problemDialog.IsDisposed) { problemDialog.BringUp(); return; }   // one at a time
            ChoiceDialog d = new ChoiceDialog(message, detail, SystemIcons.Warning);
            if (offerWait) d.AddButton(Tr.T("Wait"), true, OnPageWait);   // the first button is the default one
            d.AddButton(Tr.T("Reload"), true, delegate { Reload(recreateWebView); });
            d.AddButton(Tr.T("Show log file"), false, Launcher.ShowLogFile);
            d.AddButton(Tr.T("Quit"), true, delegate { BeginQuit("Quit after an error"); });
            d.FormClosed += delegate { if (problemDialog == d) { problemDialog = null; problemIsUnresponsive = false; } };
            problemDialog = d;
            problemIsUnresponsive = offerWait;
            d.ShowNear(window);
        }

        void CloseProblemDialog()
        {
            ChoiceDialog d = problemDialog;
            problemDialog = null;
            problemIsUnresponsive = false;
            if (d != null && !d.IsDisposed) d.Close();
        }

        void Reload(bool recreateWebView)
        {
            if (Closing) return;
            pageUnresponsive = false;
            StopTimer(ref askAgainTimer);
            Launcher.Log("Reloading the app page.");
            if (window != null) { if (recreateWebView) window.RecreateWebView(); else window.ReloadApp(); }
            else Launcher.OpenUi(Launcher.Port, Launcher.Token);
        }

        void OnRExited()
        {
            if (exiting || fatal) return;
            if (Launcher.Quitting) return;   // the quit sequence is waiting for exactly this
            if (!ready) return;              // a start-up failure: the start-up worker reports it
            int code = Launcher.RExitCode;
            Launcher.Log("R exited (exit code " + Launcher.RExitCodeText + "); closing the launcher.");
            if (code != 0)
            {
                // Not the normal stop (idle window / quit request): tell the user instead of vanishing.
                ShowFatal(Tr.F("The LCQC engine stopped unexpectedly (exit code {0}). Unsaved work in the app window is lost. Please start LCQC again.",
                               Launcher.RExitCodeText) +
                          "\n\n" + Tr.F("Last lines of the log:\n\n{0}\n\nFull log:\n{1}", Launcher.LogTail(12), Launcher.LogFile));
                exitCode = 1;
            }
            else if (window != null && !window.IsDisposed && window.Visible)
            {
                // A clean stop while the app window is open: in window mode only the launcher's quit request should
                // stop R, but R still stops by itself after a long idle time (LCQC_IDLE_GRACE, set by the launcher;
                // or no reload after an app error). The window is dead from then on, so say so instead of vanishing.
                ShowFatal(Tr.T("The LCQC calculation engine has stopped. Please start LCQC again.") +
                          "\n\n" + Tr.F("Last lines of the log:\n\n{0}\n\nFull log:\n{1}", Launcher.LogTail(12), Launcher.LogFile));
            }
            ExitAll();
        }

        // ---------------------------------------------------------------- quitting
        void OnWindowCloseRequested(bool shutdown)
        {
            if (shutdown)
            {
                // Windows is ending the session (WM_ENDSESSION, after every program agreed): no time for a graceful
                // stop, and Windows ends this process soon after the window's WndProc returns, so stop R right here.
                // (We are inside that WndProc: closing and disposing the window must wait until it returns.)
                Launcher.SetQuitting();
                Launcher.Log("Windows is ending the session; stopping R.");
                Launcher.KillR();
                Launcher.DeletePortFile();
                Post(ExitAll);
                return;
            }
            BeginQuit("app window closed");
        }

        // Window close / tray Quit / Quit button: hide everything at once, then stop R in the background - politely
        // through the quit endpoint (R ends its sessions and exits by itself), forcefully if that does not work.
        void BeginQuit(string why)
        {
            if (Closing) return;
            Launcher.SetQuitting();
            Launcher.Log("Quitting (" + why + ").");
            StopActivationListener();   // a new launch now waits for us to exit and then starts afresh
            Launcher.DeletePortFile();
            bool wasReady = ready;
            if (!wasReady) exitCode = 2;   // cancelled during start-up
            HideAll();
            Thread t = new Thread(delegate()
            {
                try { if (wasReady) Launcher.StopRGracefully(); else Launcher.KillR(); }
                catch (Exception ex) { Launcher.Log("Quit: " + ex.Message); }
                Post(ExitAll);
            });
            t.IsBackground = true;
            t.Start();
        }

        void HideAll()
        {
            CloseDialogs();
            if (window != null && !window.IsDisposed) window.Hide();
            if (splash != null) splash.Hide();
            if (tray != null) tray.Visible = false;
        }

        void CloseDialogs()
        {
            ChoiceDialog a = problemDialog, b = infoDialog;
            problemDialog = null; infoDialog = null;
            if (a != null && !a.IsDisposed) a.Close();
            if (b != null && !b.IsDisposed) b.Close();
        }

        void ExitAll()
        {
            if (exiting) return;
            exiting = true;
            StopActivationListener();
            Launcher.SessionErrorHandler = null;
            Launcher.RExitedHandler = null;
            Launcher.SessionCountHandler = null;
            StopTimer(ref updateTimer);
            StopTimer(ref askAgainTimer);
            StopTimer(ref connectionTimer);
            CloseDialogs();
            if (tray != null) { tray.Visible = false; tray.Dispose(); tray = null; }
            CloseSplash();
            if (window != null) { AppWindow w = window; window = null; try { w.CloseForExit(); w.Dispose(); } catch { } }
            ExitThread();
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) { StopActivationListener(); try { invoker.Dispose(); } catch { } }
            base.Dispose(disposing);
        }

        // ---------------------------------------------------------------- second launch -> show the window
        void StartActivationListener()
        {
            try
            {
                activateEvent = new EventWaitHandle(false, EventResetMode.AutoReset, ActivateEventName);
                activateWait = ThreadPool.RegisterWaitForSingleObject(activateEvent, delegate { Post(OnActivateRequest); }, null, Timeout.Infinite, false);
            }
            catch (Exception ex) { Launcher.Log("Activation event unavailable: " + ex.Message); }
        }

        void StopActivationListener()
        {
            try { if (activateWait != null) activateWait.Unregister(null); } catch { }
            try { if (activateEvent != null) activateEvent.Dispose(); } catch { }
            activateWait = null;
            activateEvent = null;
        }

        void OnActivateRequest()
        {
            if (fatal && !exiting)
            {
                // The final error message is open (its own modal loop runs this): show it, so the user can read and close it.
                Launcher.Log("Another LCQC launch asked for the window; showing the error message.");
                IntPtr box = Native.MessageBoxOfThisThread();
                if (box != IntPtr.Zero)
                {
                    Native.SetForegroundWindow(box);
                    if (Native.GetForegroundWindow() != box) Native.Flash(box);
                }
                return;
            }
            if (Closing) return;
            Launcher.Log("Another LCQC launch asked for the window.");
            if (window != null) window.BringToFrontFromOutside();
            else if (splash != null) { splash.WindowState = FormWindowState.Normal; splash.Activate(); }
            else if (ready) Launcher.OpenUi(Launcher.Port, Launcher.Token);
        }

        // ---------------------------------------------------------------- browser mode tray icon
        void ShowTray()
        {
            if (tray != null) return;
            tray = new NotifyIcon();
            try { tray.Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { tray.Icon = SystemIcons.Application; }
            string tip = Tr.T("LCQC (running)");
            tray.Text = tip.Length > 63 ? tip.Substring(0, 63) : tip;   // NotifyIcon refuses longer tool tips
            ContextMenu menu = new ContextMenu();
            MenuItem open = menu.MenuItems.Add(Tr.T("Open LCQC"), delegate { Launcher.OpenUi(Launcher.Port, Launcher.Token); });
            open.DefaultItem = true;
            menu.MenuItems.Add(Tr.T("Show log file"), delegate { Launcher.ShowLogFile(); });
            menu.MenuItems.Add("-");
            if (!string.IsNullOrEmpty(BuildInfo.UpdateUrl))   // as in the window menu: no update feed, no update items
            {
                menu.MenuItems.Add(Tr.T("Check for updates\u2026"), delegate { OnMenuCommand(AppWindow.CmdCheckUpdates); });
                trayAutoItem = menu.MenuItems.Add(Tr.T("Check for updates automatically"), delegate { OnMenuCommand(AppWindow.CmdAutoUpdate); });
                trayAutoItem.Checked = settings.AutoUpdateCheck;
            }
            menu.MenuItems.Add(Tr.T("About LCQC"), delegate { OnMenuCommand(AppWindow.CmdAbout); });
            menu.MenuItems.Add("-");
            menu.MenuItems.Add(Tr.T("Quit LCQC"), delegate { BeginQuit("Quit in the tray menu"); });
            tray.ContextMenu = menu;
            tray.DoubleClick += delegate { Launcher.OpenUi(Launcher.Port, Launcher.Token); };
            tray.BalloonTipClicked += delegate { if (balloonUrl != null) Launcher.OpenExternal(balloonUrl); };
            tray.Visible = true;
        }

        // ---------------------------------------------------------------- menu commands (system menu / tray)
        void OnMenuCommand(int id)
        {
            if (Closing) return;
            if (id == AppWindow.CmdShowLog) Launcher.ShowLogFile();
            else if (id == AppWindow.CmdCheckUpdates) CheckForUpdatesNow();
            else if (id == AppWindow.CmdAutoUpdate)
            {
                settings.AutoUpdateCheck = !settings.AutoUpdateCheck;
                settings.Save();
                Launcher.Log("Automatic update check turned " + (settings.AutoUpdateCheck ? "on." : "off."));
                if (window != null) window.SetAutoUpdateChecked(settings.AutoUpdateCheck);
                if (trayAutoItem != null) trayAutoItem.Checked = settings.AutoUpdateCheck;
            }
            else if (id == AppWindow.CmdAbout) ShowAbout();
        }

        void ShowInfo(string message, string detail, Icon icon, string primary, MethodInvoker primaryAction, string secondary)
        {
            if (infoDialog != null && !infoDialog.IsDisposed) infoDialog.Close();
            ChoiceDialog d = new ChoiceDialog(message, detail, icon);
            d.AddButton(primary, true, primaryAction);
            if (secondary != null) d.AddButton(secondary, true, null);
            d.FormClosed += delegate { if (infoDialog == d) infoDialog = null; };
            infoDialog = d;
            d.ShowNear(window);
        }

        void ShowAbout()
        {
            string wv = window != null && window.RuntimeVersion != null ? window.RuntimeVersion
                      : Tr.T("not in use (the app opens in your web browser)");
            ShowInfo(Tr.F("LCQC {0}", BuildInfo.Version),
                     Tr.F("Build: {0}\nProgram folder: {1}\nData folder: {2}\nWebView2 runtime: {3}",
                          BuildInfo.Commit, Launcher.InstallDir, Launcher.DataDir, wv),
                     SystemIcons.Information, Tr.T("OK"), null, null);
        }

        // ---------------------------------------------------------------- update checks
        void ScheduleAutoUpdateCheck()
        {
            if (Closing || updateTimer != null) return;
            string off = AutoUpdateOffReason();
            if (off != null) { Launcher.Log("Automatic update check off (" + off + ")."); return; }
            System.Windows.Forms.Timer t = new System.Windows.Forms.Timer();
            t.Interval = 15000;   // let the app settle first
            t.Tick += delegate
            {
                t.Stop();
                // The user may have quit (or a final error come up) in the meantime: no network request then.
                if (Closing) return;
                if (AutoUpdateOffReason() == null) RunUpdateCheck(false);
            };
            updateTimer = t;
            t.Start();
        }

        string AutoUpdateOffReason()
        {
            if (!settings.AutoUpdateCheck) return "turned off by the user";
            if (Environment.GetEnvironmentVariable("LCQC_NO_UPDATE_CHECK") == "1") return "LCQC_NO_UPDATE_CHECK=1";
            if (string.IsNullOrEmpty(BuildInfo.UpdateUrl)) return "no update feed in this build";
            return null;
        }

        void CheckForUpdatesNow()
        {
            if (string.IsNullOrEmpty(BuildInfo.UpdateUrl))
            {
                ShowInfo(Tr.T("This version of LCQC cannot check for updates."), null, SystemIcons.Information, Tr.T("OK"), null, null);
                return;
            }
            if (manualCheckRunning) return;
            manualCheckRunning = true;
            RunUpdateCheck(true);
        }

        void RunUpdateCheck(bool manual)
        {
            Launcher.Log(manual ? "Checking for updates (requested by the user)." : "Checking for updates.");
            try
            {
                UpdateChecker.CheckAsync(BuildInfo.Version, BuildInfo.UpdateUrl, BuildInfo.DownloadUrl, Launcher.UpdateStateFile, manual,
                                         delegate(UpdateResult r) { Post(delegate { OnUpdateResult(r, manual); }); });
            }
            catch (Exception ex)
            {
                UpdateResult r = new UpdateResult();
                r.Error = ex.Message;
                OnUpdateResult(r, manual);
            }
        }

        void OnUpdateResult(UpdateResult r, bool manual)
        {
            if (manual) manualCheckRunning = false;
            if (Closing) return;
            if (r == null) { r = new UpdateResult(); r.Error = "no result"; }
            if (r.Skipped) Launcher.Log("Update check skipped (already checked within the last 24 h).");
            else if (!r.Ok) Launcher.Log("Update check failed: " + r.Error);
            else Launcher.Log("Update check: latest version " + r.LatestVersion + (r.Newer ? " - newer than " + BuildInfo.Version + "." : " - up to date."));

            bool newer = r.Ok && r.Newer && !string.IsNullOrEmpty(r.LatestVersion);
            if (manual)
            {
                if (newer)
                {
                    string page = r.PageUrl;
                    ShowInfo(Tr.F("LCQC {0} is available. You are using version {1}.", r.LatestVersion, BuildInfo.Version), null,
                             SystemIcons.Information, Tr.T("Download"), delegate { Launcher.OpenExternal(page); }, Tr.T("Not now"));
                }
                else if (r.Ok)
                    ShowInfo(Tr.F("You are using the latest version of LCQC ({0}).", BuildInfo.Version), null,
                             SystemIcons.Information, Tr.T("OK"), null, null);
                else
                    ShowInfo(Tr.T("LCQC could not check for updates. Please check the internet connection and try again later."),
                             string.IsNullOrEmpty(r.Error) ? null : Tr.F("Details: {0}", r.Error), SystemIcons.Warning, Tr.T("OK"), null, null);
                return;
            }
            if (!newer || string.IsNullOrEmpty(r.PageUrl)) return;
            if (string.Equals(r.LatestVersion, settings.DismissedVersion, StringComparison.OrdinalIgnoreCase))
            {
                Launcher.Log("Update notice for " + r.LatestVersion + " not shown (dismissed earlier).");
                return;
            }
            if (window != null)
            {
                barUrl = r.PageUrl;
                barVersion = r.LatestVersion;
                window.ShowUpdateBar(r.LatestVersion);
            }
            else if (tray != null)
            {
                balloonUrl = r.PageUrl;
                tray.ShowBalloonTip(15000, "LCQC",
                                    Tr.F("LCQC {0} is available.", r.LatestVersion) + " " + Tr.T("Click here to open the download page."),
                                    ToolTipIcon.Info);
            }
        }
    }

    // -------------------------------------------------------------------- non-modal message box
    // A small dialog with buttons that does not block the UI thread (no nested message loop), so R's events keep
    // flowing while it is open. Owned by the app window when there is one; otherwise top-most with a taskbar entry.
    internal sealed class ChoiceDialog : Form
    {
        readonly FlowLayoutPanel buttons;
        Form anchor;

        public ChoiceDialog(string message, string detail, Icon icon)
        {
            Text = "LCQC";
            Font = SystemFonts.MessageBoxFont;
            FormBorderStyle = FormBorderStyle.FixedDialog;
            MaximizeBox = false;
            MinimizeBox = false;
            StartPosition = FormStartPosition.Manual;
            AutoSize = true;
            AutoSizeMode = AutoSizeMode.GrowAndShrink;
            BackColor = SystemColors.Window;
            try { Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { }

            float sc = 1f;
            try { using (Graphics g = Graphics.FromHwnd(IntPtr.Zero)) sc = g.DpiX / 96f; } catch { }
            int px8 = (int)(8 * sc), px16 = (int)(16 * sc);

            TableLayoutPanel root = new TableLayoutPanel();
            root.AutoSize = true;
            root.AutoSizeMode = AutoSizeMode.GrowAndShrink;
            root.ColumnCount = 2;
            root.RowCount = 3;
            root.Padding = new Padding(px16, px16, px16, px8);

            PictureBox pic = new PictureBox();
            pic.SizeMode = PictureBoxSizeMode.Zoom;
            pic.Size = new Size((int)(32 * sc), (int)(32 * sc));
            pic.Margin = new Padding(0, 0, px16, 0);
            if (icon != null) { try { pic.Image = icon.ToBitmap(); } catch { } }
            root.Controls.Add(pic, 0, 0);
            root.SetRowSpan(pic, 2);

            Label msg = new Label();
            msg.AutoSize = true;
            msg.MaximumSize = new Size((int)(430 * sc), 0);
            msg.Margin = new Padding(0, (int)(6 * sc), 0, px8);
            msg.Text = message;
            root.Controls.Add(msg, 1, 0);

            if (!string.IsNullOrEmpty(detail))
            {
                Label det = new Label();
                det.AutoSize = true;
                det.MaximumSize = new Size((int)(430 * sc), 0);
                det.Margin = new Padding(0, 0, 0, px8);
                det.ForeColor = SystemColors.GrayText;
                det.Text = detail;
                root.Controls.Add(det, 1, 1);
            }

            buttons = new FlowLayoutPanel();
            buttons.AutoSize = true;
            buttons.AutoSizeMode = AutoSizeMode.GrowAndShrink;
            buttons.FlowDirection = FlowDirection.LeftToRight;
            buttons.WrapContents = false;
            buttons.Anchor = AnchorStyles.Right;
            buttons.Margin = new Padding(0, px8, 0, 0);
            root.Controls.Add(buttons, 0, 2);
            root.SetColumnSpan(buttons, 2);
            Controls.Add(root);
        }

        // closes: the button also closes the dialog (before its action runs).
        public void AddButton(string text, bool closes, MethodInvoker action)
        {
            Button b = new Button();
            b.Text = text;
            b.AutoSize = true;
            b.MinimumSize = new Size(Math.Max(75, (int)(88 * Font.Height / 15f)), 0);
            b.UseVisualStyleBackColor = true;
            b.Click += delegate
            {
                if (closes && !IsDisposed) Close();
                if (action != null) action();
            };
            buttons.Controls.Add(b);
            if (buttons.Controls.Count == 1) AcceptButton = b;
        }

        public void ShowNear(Form owner)
        {
            bool owned = owner != null && !owner.IsDisposed && owner.Visible;
            anchor = owned ? owner : null;
            ShowInTaskbar = !owned;
            TopMost = !owned;
            if (owned)
            {
                Show(owner);
                // Minimised (we are hidden with it) or in the background: Windows will not bring us forward, so flash.
                if (owner.WindowState == FormWindowState.Minimized || Native.GetForegroundWindow() != owner.Handle)
                    Native.Flash(owner.Handle);
            }
            else Show();
            BringUp();
        }

        protected override void OnLoad(EventArgs e)
        {
            base.OnLoad(e);
            // The size is known only now (auto-sized): centre over the app window, else on the screen.
            Rectangle area = anchor != null && anchor.WindowState != FormWindowState.Minimized ? anchor.Bounds : Screen.PrimaryScreen.WorkingArea;
            Rectangle wa = Screen.FromRectangle(area).WorkingArea;
            int x = area.Left + (area.Width - Width) / 2, y = area.Top + (area.Height - Height) / 2;
            Location = new Point(Math.Max(wa.Left, Math.Min(x, wa.Right - Width)), Math.Max(wa.Top, Math.Min(y, wa.Bottom - Height)));
        }

        public void BringUp()
        {
            if (IsDisposed) return;
            if (WindowState == FormWindowState.Minimized) WindowState = FormWindowState.Normal;
            Activate();
        }
    }
}
