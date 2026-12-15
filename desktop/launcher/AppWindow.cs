// LCQC's own app window: the Shiny UI in a WebView2 control (Microsoft Edge WebView2 Runtime, part of
// Windows 10/11), so the app has its own window and taskbar entry instead of a browser tab.
// C# 5 only (see LCQC-launcher.cs).
//
// This is the ONLY file that uses the WebView2 SDK. If its DLLs are missing or broken, the JIT fails when this
// class is first used; callers catch that and fall back to the browser (so keep WebView2 types out of other files,
// and out of this class's static/value-type fields).

using System;
using System.Drawing;
using System.IO;
using System.Net;
using System.Runtime.CompilerServices;
using System.Text;
using System.Threading.Tasks;
using System.Windows.Forms;
using Microsoft.Web.WebView2.Core;
using WebView2Control = Microsoft.Web.WebView2.WinForms.WebView2;

namespace LcqcDesktop
{
    internal sealed class AppWindow : Form
    {
        // System-menu command ids: below 0xF000 and with the low 4 bits clear (Windows uses those bits internally).
        internal const int CmdShowLog = 0x1010, CmdCheckUpdates = 0x1020, CmdAutoUpdate = 0x1030, CmdAbout = 0x1040;

        readonly string userDataFolder, appOrigin;
        readonly UserSettings settings;   // null for the off-screen smoke-test window: bounds are neither restored nor saved
        readonly bool offscreen;
        WebView2Control web;
        bool coreReady, allowClose, initFailed;
        bool browserGone;     // the WebView2 browser process of `web` has exited: that control is dead, only a new one helps
        bool closeCheck;      // the user asked to close: the unsaved-data check / question is under way
        bool probing;         // waiting for an unresponsive page to answer again (see OnProcessFailed)
        DateTime ownReloadUntil = DateTime.MinValue;   // a reload we started ourselves (ReloadApp) is not blocked
        int earlyRestarts;    // browser-process restarts before the app was requested (bounded: see OnProcessFailed)
        string pendingUrl, appUrl;
        string lastSaveDir;   // folder of the last download saved in this run (the Save As dialog starts there)
        string loadingStatus = Tr.T("Starting LCQC\u2026");
        TableLayoutPanel infoBar;
        Label infoText;
        FormWindowState lastState = FormWindowState.Normal;

        public event Action<string> WebViewFailed;    // initialisation failed: the owner falls back to the browser
        public event Action<bool> PageFailed;         // the page's process died (true = the whole WebView2 browser process)
        public event Action PageUnresponsive;         // the page stopped responding (busy or hung; it may recover)
        public event Action PageResponsive;           // ... and has answered again
        public event Action<bool> CloseRequested;     // the user closed the window (true: Windows is ending the session): the owner quits LCQC
        public event Action<int> MenuCommand;         // one of the Cmd* system-menu items
        public event Action UpdateDownload, UpdateDismissed;

        public string RuntimeVersion { get; private set; }

        // The installed WebView2 Runtime's version, or null (runtime missing, SDK DLLs missing, ...).
        [MethodImpl(MethodImplOptions.NoInlining)]
        internal static string AvailableRuntimeVersion()
        {
            return CoreWebView2Environment.GetAvailableBrowserVersionString();
        }

        public AppWindow(int port, string userDataFolder, UserSettings settings, bool offscreen)
        {
            this.userDataFolder = userDataFolder;
            this.settings = settings;
            this.offscreen = offscreen;
            appOrigin = "http://127.0.0.1:" + port + "/";

            Text = "LCQC";
            AutoScaleMode = AutoScaleMode.None;   // bounds are stored and restored in screen pixels
            BackColor = Color.White;
            try { Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { }
            MinimumSize = new Size(Px(640), Px(480));

            web = NewWebView();
            Controls.Add(web);
            infoBar = BuildInfoBar();
            infoBar.Visible = false;
            Controls.Add(infoBar);
            // Docking is laid out from the back of the z-order: the Fill control must be in front so the bar keeps its strip.
            web.BringToFront();

            if (offscreen)
            {
                // Smoke test: a real window (WebView2 needs one) that nobody sees, never activated, not in the taskbar/Alt+Tab.
                FormBorderStyle = FormBorderStyle.FixedToolWindow;
                ShowInTaskbar = false;
                StartPosition = FormStartPosition.Manual;
                Bounds = new Rectangle(-32000, -32000, 1280, 800);
            }
            else PlaceWindow();
            Shown += delegate { InitWebView(); };
        }

        protected override bool ShowWithoutActivation { get { return offscreen; } }

        static int Px(int v)
        {
            try { using (Graphics g = Graphics.FromHwnd(IntPtr.Zero)) return (int)Math.Round(v * g.DpiX / 96f); }
            catch { return v; }
        }

        WebView2Control NewWebView()
        {
            WebView2Control w = new WebView2Control();
            w.Dock = DockStyle.Fill;
            w.DefaultBackgroundColor = Color.White;   // no dark flash before the first page paints
            // The control raises KeyDown for the browser's shortcut keys; Handled = the browser does not act on it.
            w.KeyDown += OnBrowserKeyDown;
            return w;
        }

        // F5, Ctrl+R (and Ctrl+F5, Shift+F5, Ctrl+Shift+R, the keyboard's Refresh key) would reload the page and start a
        // new, empty session: everything loaded or calculated would be gone without a word. Only these keys are
        // blocked, and only while the page is connected to R (as in IsUnwantedReload): a page that has already lost
        // its session (e.g. after its problem dialog was closed) has nothing left to lose, and the key is the way back.
        // Copy/paste, Ctrl+F (find), zoom and printing keep working.
        void OnBrowserKeyDown(object sender, KeyEventArgs e)
        {
            Keys k = e.KeyCode;
            if (k == Keys.F5 || k == Keys.BrowserRefresh || (k == Keys.R && e.Control && !e.Alt))
            {
                if (Launcher.OpenSessions <= 0) return;
                e.Handled = true;
                Launcher.Log("Ignored a reload key (" + e.KeyData + ").");
            }
        }

        // ---------------------------------------------------------------- window placement
        void PlaceWindow()
        {
            Rectangle wa = Screen.PrimaryScreen.WorkingArea;
            // In 96-dpi units like the rest of the layout (the working area is in real pixels): at 150 % a fixed 1500 x 950
            // would open a window the size of a 1000 x 633 one at 100 %.
            int w = Math.Min(Px(1500), wa.Width - Px(40)), h = Math.Min(Px(950), wa.Height - Px(40));
            Rectangle b = new Rectangle(wa.Left + (wa.Width - w) / 2, wa.Top + (wa.Height - h) / 2, w, h);
            if (settings != null && settings.Bounds.Width >= 200 && settings.Bounds.Height >= 150)
            {
                // Clamp the saved bounds into the working area of the screen showing most of them (or the nearest
                // screen), so a window saved on a now-disconnected monitor never opens out of sight.
                Rectangle s = settings.Bounds;
                Rectangle swa = Screen.FromRectangle(s).WorkingArea;
                int sw = Math.Min(s.Width, swa.Width), sh = Math.Min(s.Height, swa.Height);
                b = new Rectangle(Math.Max(swa.Left, Math.Min(s.X, swa.Right - sw)),
                                  Math.Max(swa.Top, Math.Min(s.Y, swa.Bottom - sh)), sw, sh);
            }
            StartPosition = FormStartPosition.Manual;
            Bounds = b;
            if (settings != null && settings.Maximized) WindowState = FormWindowState.Maximized;
        }

        protected override void OnResize(EventArgs e)
        {
            base.OnResize(e);
            if (WindowState != FormWindowState.Minimized) lastState = WindowState;
        }

        void SaveWindowState()
        {
            if (settings == null || !Visible) return;
            FormWindowState st = WindowState;
            settings.Bounds = st == FormWindowState.Normal ? Bounds : RestoreBounds;
            settings.Maximized = st == FormWindowState.Maximized ||
                                 (st == FormWindowState.Minimized && lastState == FormWindowState.Maximized);
            settings.Save();
        }

        protected override void OnFormClosing(FormClosingEventArgs e)
        {
            if (!allowClose)
            {
                // Closing the window quits LCQC; the owner hides us and stops R (we are closed afterwards). Windows
                // ending the session never comes here: see WndProc (WM_QUERYENDSESSION / WM_ENDSESSION).
                e.Cancel = true;
                if (!closeCheck) ConfirmClose();
            }
            base.OnFormClosing(e);
        }

        // Asks first when the page reports loaded data (the app sets window.lcqcHasData = true once a chromatogram
        // is loaded), as quitting discards it.
        async void ConfirmClose()
        {
            closeCheck = true;
            try
            {
                if (await PageHasData())
                {
                    if (IsDisposed || allowClose) return;
                    if (WindowState == FormWindowState.Minimized) Native.ShowWindow(Handle, Native.SW_RESTORE);
                    DialogResult r = MessageBox.Show(this,
                        Tr.T("Do you want to quit LCQC?\n\nThe chromatogram and results open in LCQC will be lost unless you have saved or exported them."),
                        "LCQC", MessageBoxButtons.YesNo, MessageBoxIcon.Warning, MessageBoxDefaultButton.Button2);
                    if (r != DialogResult.Yes) { Launcher.Log("Closing cancelled by the user (data loaded)."); return; }
                }
                if (IsDisposed || allowClose) return;
                SaveWindowState();
                if (CloseRequested != null) CloseRequested(false);
            }
            finally { closeCheck = false; }
        }

        // Whether the app page says it holds loaded data. Never waits long: a page that is busy, broken or does not
        // say (an older app) counts as "no data", and closing then works as it always did.
        const int CloseCheckTimeoutMs = 1500;

        async Task<bool> PageHasData()
        {
            try
            {
                if (!coreReady || browserGone || initFailed || appUrl == null) return false;
                CoreWebView2 core = web.CoreWebView2;
                string src = core.Source;
                if (src == null || !src.StartsWith(appOrigin, StringComparison.OrdinalIgnoreCase)) return false;
                Task<string> t = core.ExecuteScriptAsync("window.lcqcHasData === true");
                if (await Task.WhenAny(t, Task.Delay(CloseCheckTimeoutMs)) != t)
                {
                    Launcher.Log("The page did not answer the unsaved-data check within " + CloseCheckTimeoutMs + " ms; closing without asking.");
                    return false;
                }
                return t.Result == "true";
            }
            catch (Exception ex) { Launcher.Log("Unsaved-data check: " + ex.Message); return false; }
        }

        // Whether the app page shows Shiny's grey "disconnected" overlay (lost its session). Null: no answer in time.
        public async Task<bool?> PageShowsDisconnected()
        {
            try
            {
                if (!coreReady || browserGone || initFailed || appUrl == null) return null;
                CoreWebView2 core = web.CoreWebView2;
                string src = core.Source;
                if (src == null || !src.StartsWith(appOrigin, StringComparison.OrdinalIgnoreCase)) return false;
                Task<string> t = core.ExecuteScriptAsync("!!document.getElementById('shiny-disconnected-overlay')");
                if (await Task.WhenAny(t, Task.Delay(3000)) != t) return null;
                return t.Result == "true";
            }
            catch (Exception ex) { Launcher.Log("Connection check: " + ex.Message); return null; }
        }

        // Closes the window for good (the owner is exiting or switching to the browser).
        public void CloseForExit()
        {
            if (IsDisposed) return;
            SaveWindowState();
            allowClose = true;
            Close();
        }

        // A second LCQC.exe asked us to show ourselves (it allowed us to take the foreground).
        public void BringToFrontFromOutside()
        {
            if (IsDisposed || !Visible) return;
            if (WindowState == FormWindowState.Minimized) Native.ShowWindow(Handle, Native.SW_RESTORE);
            Activate();
            BringToFront();
            Native.SetForegroundWindow(Handle);
            if (Native.GetForegroundWindow() != Handle) Native.Flash(Handle);
        }

        // ---------------------------------------------------------------- WebView2 set-up
        // WebView2 normally starts in 1-3 s. A runtime that never answers (broken install, a policy, an antivirus holding
        // its files) would leave a blank window for good, so after this long we give up and use the browser instead.
        const int InitTimeoutMs = 60000;

        async void InitWebView()
        {
            WebView2Control w = web;
            // Per attempt (RecreateWebView starts another one on a new control): settled = succeeded or failed;
            // timedOut = we already gave up on it, so a late completion must change nothing.
            bool settled = false, timedOut = false;
            System.Windows.Forms.Timer timeout = new System.Windows.Forms.Timer();
            timeout.Interval = InitTimeoutMs;
            timeout.Tick += delegate
            {
                timeout.Stop();
                timeout.Dispose();
                if (settled || IsDisposed || w != web || coreReady || initFailed) return;
                timedOut = true;
                initFailed = true;
                Launcher.Log("WebView2 initialisation did not finish within " + (InitTimeoutMs / 1000) + " s.");
                if (WebViewFailed != null) WebViewFailed("timed out");
            };
            timeout.Start();
            try
            {
                Directory.CreateDirectory(userDataFolder);
                CoreWebView2Environment env = await CoreWebView2Environment.CreateAsync(null, userDataFolder, new CoreWebView2EnvironmentOptions());
                if (IsDisposed || w != web || timedOut) return;
                await w.EnsureCoreWebView2Async(env);
                if (IsDisposed || w != web || timedOut) return;

                CoreWebView2 core = w.CoreWebView2;
                CoreWebView2Settings s = core.Settings;
                s.AreDevToolsEnabled = Environment.GetEnvironmentVariable("LCQC_DEVTOOLS") == "1";
                s.IsStatusBarEnabled = false;
                s.AreDefaultContextMenusEnabled = true;    // copy / paste
                s.IsZoomControlEnabled = true;
                s.IsPasswordAutosaveEnabled = false;
                s.IsGeneralAutofillEnabled = false;
                // A horizontal swipe on a touch screen is "Back": it would leave the app for the loading page (see
                // OnNavigationStarting). Newer than the settings above, so an old runtime may lack it: never worth
                // falling back to the browser for.
                try { s.IsSwipeNavigationEnabled = false; } catch (Exception ex) { Launcher.Log("IsSwipeNavigationEnabled not supported: " + ex.Message); }
                core.NewWindowRequested += OnNewWindowRequested;
                core.NavigationStarting += OnNavigationStarting;
                core.ProcessFailed += OnProcessFailed;
                // No "Reload" in the right-click menu (it would discard the analysis, see OnBrowserKeyDown).
                try { core.ContextMenuRequested += OnContextMenuRequested; }
                catch (Exception ex) { Launcher.Log("ContextMenuRequested not supported: " + ex.Message); }
                // Old runtimes lack it too; downloads then simply go to the Downloads folder (WebView2's default).
                try { core.DownloadStarting += OnDownloadStarting; }
                catch (Exception ex) { Launcher.Log("Downloads use WebView2's default handling (" + ex.Message + ")."); }
                RuntimeVersion = env.BrowserVersionString;
                coreReady = true;
                initFailed = false;
                Launcher.Log("WebView2 ready (runtime " + RuntimeVersion + ", data " + userDataFolder + ").");

                if (pendingUrl != null) { string u = pendingUrl; pendingUrl = null; core.Navigate(u); }
                else core.NavigateToString(LoadingPage());
            }
            catch (Exception ex)
            {
                if (IsDisposed || w != web || timedOut) return;
                initFailed = true;
                Launcher.Log("WebView2 initialisation failed: " + ex.GetType().Name + ": " + ex.Message);
                if (WebViewFailed != null) WebViewFailed(ex.Message);
            }
            finally
            {
                settled = true;
                timeout.Stop();
                timeout.Dispose();
            }
        }

        // The WebView2 browser process has gone (crash, or killed): that control cannot be used again, so build a
        // new one and load the app in it (or the loading page, before the app was requested).
        public void RecreateWebView()
        {
            if (IsDisposed) return;
            WebView2Control old = web;
            coreReady = false;
            browserGone = false;
            probing = false;
            initFailed = false;   // a new attempt; anything still pending for the old control is ignored (w != web)
            web = NewWebView();
            Controls.Add(web);
            web.BringToFront();
            Controls.Remove(old);
            try { old.Dispose(); } catch { }
            if (appUrl != null) pendingUrl = appUrl;
            InitWebView();
        }

        public void NavigateToApp(string url)
        {
            appUrl = url;
            if (browserGone) RecreateWebView();   // e.g. crashed while R was starting; the new control loads appUrl
            else if (coreReady) web.CoreWebView2.Navigate(url);
            else pendingUrl = url;
        }

        public void ReloadApp()
        {
            // A dead browser process cannot reload anything (and Reload may come from a dialog opened for an earlier,
            // lesser problem, which did not ask for a new control): build a new one.
            if (initFailed || browserGone) { RecreateWebView(); return; }
            if (!coreReady) return;
            string src = web.CoreWebView2.Source;
            if (src != null && src.StartsWith(appOrigin, StringComparison.OrdinalIgnoreCase))
            {
                ownReloadUntil = DateTime.UtcNow.AddSeconds(10);   // the user chose Reload in our dialog: let it through
                web.CoreWebView2.Reload();
            }
            else if (appUrl != null) web.CoreWebView2.Navigate(appUrl);
        }

        public void SetLoadingStatus(string text)
        {
            loadingStatus = text;
            if (!coreReady || appUrl != null) return;
            try { web.CoreWebView2.ExecuteScriptAsync("var e=document.getElementById('s');if(e)e.textContent=" + JsString(text) + ";"); }
            catch { }
        }

        // ---------------------------------------------------------------- navigation policy
        // Links to other sites (DOI links, documentation, ...) open in the user's normal browser; only the app itself
        // is shown in this window.
        static bool IsLocalHost(string host)
        {
            return host.Equals("127.0.0.1", StringComparison.OrdinalIgnoreCase) || host.Equals("localhost", StringComparison.OrdinalIgnoreCase);
        }

        void OnNewWindowRequested(object sender, CoreWebView2NewWindowRequestedEventArgs e)
        {
            try
            {
                Uri u;
                if (Uri.TryCreate(e.Uri, UriKind.Absolute, out u) && (u.Scheme == Uri.UriSchemeHttp || u.Scheme == Uri.UriSchemeHttps))
                {
                    e.Handled = true;
                    if (!IsLocalHost(u.Host)) { Launcher.OpenExternal(u.AbsoluteUri); return; }
                    // The app itself (a middle-click or Ctrl+click on a tab heading, window.open(...)): a second window
                    // would hold a second, empty copy of the app, left behind as a dead window when LCQC quits.
                    // Open nothing; this window stays in front.
                    Launcher.Log("Kept the app from opening a second window of itself.");
                    BeginInvoke(new MethodInvoker(delegate { if (!IsDisposed && Visible) Activate(); }));
                }
                // Anything else: WebView2's default handling.
            }
            catch (Exception ex) { Launcher.Log("NewWindowRequested: " + ex.Message); }
        }

        void OnContextMenuRequested(object sender, CoreWebView2ContextMenuRequestedEventArgs e)
        {
            try
            {
                System.Collections.Generic.IList<CoreWebView2ContextMenuItem> items = e.MenuItems;
                for (int i = items.Count - 1; i >= 0; i--)
                    if (items[i].Name == "reload") items.RemoveAt(i);
            }
            catch (Exception ex) { Launcher.Log("ContextMenuRequested: " + ex.Message); }
        }

        // A reload (F5, the context menu, location.reload(), ...) of the app page while it is connected to R would
        // replace the analysis with a new, empty session: refused. Our own Reload button (ReloadApp) and a page that
        // has already lost its session (nothing left to lose; a reload is the way back) are let through.
        bool IsUnwantedReload(CoreWebView2NavigationStartingEventArgs e, string uri)
        {
            if (DateTime.UtcNow < ownReloadUntil) { ownReloadUntil = DateTime.MinValue; return false; }
            if (Launcher.OpenSessions <= 0) return false;
            bool reload;
            try { reload = e.NavigationKind == CoreWebView2NavigationKind.Reload; }
            catch   // runtimes before NavigationKind existed: the same address as the page shown counts as a reload
            {
                string src = null;
                try { src = web.CoreWebView2.Source; } catch { }
                reload = !e.IsRedirected && string.Equals(uri, src, StringComparison.OrdinalIgnoreCase);
            }
            return reload;
        }

        void OnNavigationStarting(object sender, CoreWebView2NavigationStartingEventArgs e)
        {
            try
            {
                string uri = e.Uri ?? "";
                if (uri.StartsWith(appOrigin, StringComparison.OrdinalIgnoreCase))
                {
                    if (IsUnwantedReload(e, uri))
                    {
                        e.Cancel = true;
                        Launcher.Log("Kept the app page from being reloaded (it would discard the open analysis).");
                    }
                    return;
                }
                bool about = uri.StartsWith("about:", StringComparison.OrdinalIgnoreCase);
                if (about || uri.StartsWith("data:", StringComparison.OrdinalIgnoreCase))
                {
                    // Until the app is requested this is the loading page (NavigateToString shows up as data: / about:blank).
                    if (appUrl == null) return;
                    // Afterwards the loading page is still in the history, and going Back to it (Alt+Left, the mouse's back
                    // button, the context menu, history.back()) would drop the app's session: cancel that, quietly. So:
                    //  * any Back/Forward to such a URL;
                    //  * about: and data:text/html in any case: they would replace the app with a page (the loading page
                    //    is data:text/html; old runtimes do not report NavigationKind, so this also covers Back there).
                    // Other data: URLs (data:image/png, data:text/csv, ...) are let through: Chromium blocks pages from
                    // showing a data: URL in the top frame, so in practice these are downloads, which raise DownloadStarting
                    // (OnDownloadStarting) and leave the app page as it is. Cancelling them would silently lose the file.
                    // (Plotly's "Download plot as a png" and Shiny's download buttons use <a download>: a download straight
                    // away, with no navigation at all.)
                    if (about || IsHistoryNavigation(e) || uri.StartsWith("data:text/html", StringComparison.OrdinalIgnoreCase))
                    {
                        e.Cancel = true;
                        Launcher.Log("Kept the app page from being replaced by " + (about ? "an about:" : "a data:") + " page.");
                    }
                    return;
                }
                e.Cancel = true;
                Uri u;
                bool open = Uri.TryCreate(uri, UriKind.Absolute, out u) &&
                            (u.Scheme == Uri.UriSchemeHttp || u.Scheme == Uri.UriSchemeHttps || u.Scheme == Uri.UriSchemeMailto);
                // Log the scheme/host only (a URL may carry personal data).
                Launcher.Log("Kept a navigation out of the app window (" + (u != null ? u.Scheme + "://" + u.Host : "unparsable URL") + ")" +
                             (open ? "; opened it in the default browser." : "; not opened."));
                if (open) Launcher.OpenExternal(u.AbsoluteUri);
            }
            catch (Exception ex) { Launcher.Log("NavigationStarting: " + ex.Message); }
        }

        static bool IsHistoryNavigation(CoreWebView2NavigationStartingEventArgs e)
        {
            try { return e.NavigationKind == CoreWebView2NavigationKind.BackOrForward; }
            catch { return false; }   // runtimes before NavigationKind existed: OnNavigationStarting's URL test still applies
        }

        void OnProcessFailed(object sender, CoreWebView2ProcessFailedEventArgs e)
        {
            try
            {
                CoreWebView2ProcessFailedKind k = e.ProcessFailedKind;
                string extra = "";
                try { extra = " (reason " + e.Reason + ", exit code " + e.ExitCode + ")"; } catch { }   // newer runtimes only
                Launcher.Log("WebView2 process failed: " + k + extra + ".");
                bool browser = k == CoreWebView2ProcessFailedKind.BrowserProcessExited;
                if (browser)
                {
                    coreReady = false;
                    browserGone = true;
                    // Before the app is requested the host says nothing (no page to lose yet), so the window would stay
                    // blank while R starts: bring the loading page back now. At most twice, in case the runtime dies on
                    // every start; NavigateToApp recreates the control anyway once the app is up.
                    if (appUrl == null && earlyRestarts < 2)
                    {
                        earlyRestarts++;
                        BeginInvoke(new MethodInvoker(delegate { if (browserGone) RecreateWebView(); }));
                    }
                }
                // Unresponsive is not a crash: the page may only be busy (e.g. drawing a large plot) and come back.
                if (k == CoreWebView2ProcessFailedKind.RenderProcessUnresponsive)
                {
                    if (PageUnresponsive != null) PageUnresponsive();
                    WatchForResponse();
                    return;
                }
                // GPU/utility/frame processes are restarted by WebView2 itself; only these break the page.
                if ((browser || k == CoreWebView2ProcessFailedKind.RenderProcessExited) && PageFailed != null)
                    PageFailed(browser);
            }
            catch (Exception ex) { Launcher.Log("ProcessFailed: " + ex.Message); }
        }

        // A trivial script runs as soon as the page is free again: then PageResponsive.
        async void WatchForResponse()
        {
            if (probing || !coreReady || browserGone) return;
            probing = true;
            WebView2Control w = web;
            try { await w.CoreWebView2.ExecuteScriptAsync("1"); }
            catch (Exception ex) { Launcher.Log("Responsiveness check: " + ex.Message); return; }   // the page has gone (ProcessFailed says so)
            finally { if (w == web) probing = false; }
            if (IsDisposed || w != web) return;
            Launcher.Log("The app page is responding again.");
            if (PageResponsive != null) PageResponsive();
        }

        // ---------------------------------------------------------------- downloads
        // Plot images, CSV/PDF exports, ...: ask where to save, as any Windows program does, instead of WebView2's
        // default of dropping every file into Downloads without asking. The handler must return before the modal Save As
        // dialog runs, so the event is deferred and the dialog posted; the deferral is completed on every path, or the
        // download would hang.
        void OnDownloadStarting(object sender, CoreWebView2DownloadStartingEventArgs e)
        {
            CoreWebView2Deferral deferral;
            try { deferral = e.GetDeferral(); }
            catch (Exception ex) { Launcher.Log("DownloadStarting: " + ex.Message); return; }   // default handling
            try { BeginInvoke(new MethodInvoker(delegate { AskWhereToSave(e, deferral); })); }
            catch (Exception ex) { Launcher.Log("DownloadStarting: " + ex.Message); CompleteDeferral(deferral); }
        }

        void AskWhereToSave(CoreWebView2DownloadStartingEventArgs e, CoreWebView2Deferral deferral)
        {
            try
            {
                // Hidden (quitting) or the off-screen smoke-test window: nobody could answer the dialog.
                if (IsDisposed || !Visible || offscreen) { e.Cancel = true; return; }
                string suggested = e.ResultFilePath ?? "";   // WebView2's choice: <Downloads folder>\<file name from the server>
                string name = "", dir = null;
                try { name = Path.GetFileName(suggested); dir = Path.GetDirectoryName(suggested); } catch { }
                if (lastSaveDir != null && Directory.Exists(lastSaveDir)) dir = lastSaveDir;
                if (string.IsNullOrEmpty(dir) || !Directory.Exists(dir))
                    dir = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), "Downloads");
                string ext = "";
                try { ext = Path.GetExtension(name).TrimStart('.'); } catch { }

                using (SaveFileDialog d = new SaveFileDialog())
                {
                    d.FileName = name;
                    if (Directory.Exists(dir)) d.InitialDirectory = dir;
                    d.RestoreDirectory = true;     // leave the process's current folder alone
                    d.OverwritePrompt = true;      // WebView2 overwrites an existing file without asking
                    d.Filter = SaveFilter(ext);
                    if (IsPlainExtension(ext)) { d.DefaultExt = ext; d.AddExtension = true; }
                    if (d.ShowDialog(this) != DialogResult.OK || string.IsNullOrEmpty(d.FileName))
                    {
                        e.Cancel = true;
                        Launcher.Log("Download cancelled in the Save As dialog.");
                        return;
                    }
                    e.ResultFilePath = d.FileName;
                    try { lastSaveDir = Path.GetDirectoryName(d.FileName); } catch { }
                    // Handled stays false on purpose: WebView2's download flyout then shows the progress and the
                    // result ("Open file"), the only sign that a large export has finished (or failed).
                    Launcher.Log("Download: saving a " + Path.GetExtension(d.FileName) + " file where the user chose.");
                }
            }
            catch (Exception ex) { Launcher.Log("Save As for a download: " + ex.Message); }   // WebView2's default then applies
            finally { CompleteDeferral(deferral); }
        }

        static void CompleteDeferral(CoreWebView2Deferral deferral)
        {
            try { deferral.Complete(); } catch (Exception ex) { Launcher.Log("Download deferral: " + ex.Message); }   // e.g. the WebView2 is gone
        }

        // "PNG (*.png)|*.png|All files (*.*)|*.*" for "png" (named like Paint does, so no translation is needed).
        static string SaveFilter(string ext)
        {
            string all = Tr.T("All files") + " (*.*)|*.*";
            if (!IsPlainExtension(ext)) return all;
            string lower = ext.ToLowerInvariant();
            return ext.ToUpperInvariant() + " (*." + lower + ")|*." + lower + "|" + all;
        }

        // Only letters and digits: anything else ('|', ';', '*', ...) would break the filter string.
        static bool IsPlainExtension(string ext)
        {
            if (string.IsNullOrEmpty(ext) || ext.Length > 10) return false;
            foreach (char c in ext) if (!char.IsLetterOrDigit(c) || c > 127) return false;
            return true;
        }

        // ---------------------------------------------------------------- system menu (Alt+Space / title-bar icon)
        protected override void OnHandleCreated(EventArgs e)
        {
            base.OnHandleCreated(e);
            if (offscreen) return;
            IntPtr m = Native.GetSystemMenu(Handle, false);
            if (m == IntPtr.Zero) return;
            Native.AppendMenu(m, Native.MF_SEPARATOR, UIntPtr.Zero, null);
            Native.AppendMenu(m, Native.MF_STRING, (UIntPtr)(uint)CmdShowLog, Tr.T("Show log file"));
            // A build without an update feed (--update-url=none) cannot check, so it does not offer to.
            if (!string.IsNullOrEmpty(BuildInfo.UpdateUrl))
            {
                Native.AppendMenu(m, Native.MF_STRING, (UIntPtr)(uint)CmdCheckUpdates, Tr.T("Check for updates\u2026"));
                Native.AppendMenu(m, Native.MF_STRING | (settings != null && settings.AutoUpdateCheck ? Native.MF_CHECKED : Native.MF_UNCHECKED),
                                  (UIntPtr)(uint)CmdAutoUpdate, Tr.T("Check for updates automatically"));
            }
            Native.AppendMenu(m, Native.MF_STRING, (UIntPtr)(uint)CmdAbout, Tr.T("About LCQC"));
        }

        public void SetAutoUpdateChecked(bool on)
        {
            if (!IsHandleCreated) return;
            IntPtr m = Native.GetSystemMenu(Handle, false);
            if (m != IntPtr.Zero) Native.CheckMenuItem(m, (uint)CmdAutoUpdate, Native.MF_BYCOMMAND | (on ? Native.MF_CHECKED : Native.MF_UNCHECKED));
        }

        protected override void WndProc(ref Message m)
        {
            // Windows asks whether it may end the session (shut down, restart, sign out). Say yes but change nothing
            // yet: another program may still cancel it, and LCQC must then be as it was. Only WM_ENDSESSION says
            // that the session really ends. (Not passed on: WinForms would raise FormClosing for it.)
            if (m.Msg == Native.WM_QUERYENDSESSION)
            {
                Launcher.Log("Windows asked whether the session may end.");
                SaveWindowState();
                m.Result = (IntPtr)1;
                return;
            }
            if (m.Msg == Native.WM_ENDSESSION)
            {
                if (m.WParam == IntPtr.Zero) Launcher.Log("Windows did not end the session after all; LCQC goes on.");
                else if (!allowClose && CloseRequested != null) CloseRequested(true);
                m.Result = IntPtr.Zero;
                return;
            }
            if (m.Msg == Native.WM_SYSCOMMAND)
            {
                int id = (int)(m.WParam.ToInt64() & 0xFFF0);
                if (id == CmdShowLog || id == CmdCheckUpdates || id == CmdAutoUpdate || id == CmdAbout)
                {
                    if (MenuCommand != null) MenuCommand(id);
                    return;
                }
            }
            base.WndProc(ref m);
        }

        // ---------------------------------------------------------------- update info bar
        TableLayoutPanel BuildInfoBar()
        {
            TableLayoutPanel bar = new TableLayoutPanel();
            bar.Dock = DockStyle.Top;
            bar.AutoSize = true;
            bar.AutoSizeMode = AutoSizeMode.GrowAndShrink;
            bar.ColumnCount = 3;
            bar.RowCount = 1;
            bar.ColumnStyles.Add(new ColumnStyle(SizeType.Percent, 100f));
            bar.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
            bar.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
            bar.BackColor = Color.FromArgb(226, 241, 231);
            bar.Padding = new Padding(Px(10), Px(3), Px(6), Px(4));
            bar.Font = SystemFonts.MessageBoxFont;
            bar.Paint += delegate(object o, PaintEventArgs pe)
            {
                using (Pen p = new Pen(Color.FromArgb(170, 205, 182))) pe.Graphics.DrawLine(p, 0, bar.Height - 1, bar.Width, bar.Height - 1);
            };

            infoText = new Label();
            infoText.AutoSize = true;
            infoText.Anchor = AnchorStyles.Left;
            infoText.ForeColor = Color.FromArgb(18, 94, 58);
            bar.Controls.Add(infoText, 0, 0);

            Button dl = new Button();
            dl.Text = Tr.T("Download");
            dl.AutoSize = true;
            dl.UseVisualStyleBackColor = true;
            dl.Anchor = AnchorStyles.Right;
            dl.Click += delegate { HideUpdateBar(); if (UpdateDownload != null) UpdateDownload(); };
            bar.Controls.Add(dl, 1, 0);

            Button later = new Button();
            later.Text = Tr.T("Not now");
            later.AutoSize = true;
            later.UseVisualStyleBackColor = true;
            later.Anchor = AnchorStyles.Right;
            later.Click += delegate { HideUpdateBar(); if (UpdateDismissed != null) UpdateDismissed(); };
            bar.Controls.Add(later, 2, 0);
            return bar;
        }

        public void ShowUpdateBar(string version)
        {
            infoText.Text = Tr.F("LCQC {0} is available.", version);
            infoBar.Visible = true;
        }

        public void HideUpdateBar() { infoBar.Visible = false; }

        // ---------------------------------------------------------------- loading page
        string LoadingPage()
        {
            StringBuilder h = new StringBuilder();
            h.Append("<!DOCTYPE html><html lang=\"").Append(Tr.Lang).Append("\"><head><meta charset=\"utf-8\"><title>LCQC</title><style>");
            h.Append("html,body{height:100%;margin:0}");
            h.Append("body{display:flex;align-items:center;justify-content:center;background:#fff;color:#333;");
            h.Append("font-family:'Segoe UI',system-ui,sans-serif;cursor:default;user-select:none}");
            h.Append(".box{text-align:center;padding:0 24px}");
            h.Append("h1{color:#125e3a;font-size:30px;font-weight:600;margin:0 0 26px;letter-spacing:.3px}");
            h.Append(".sp{width:42px;height:42px;margin:0 auto 22px;border:4px solid #d7eadf;border-top-color:#125e3a;");
            h.Append("border-radius:50%;animation:r .9s linear infinite}");
            h.Append("@keyframes r{to{transform:rotate(360deg)}}");
            h.Append("#s{font-size:15px;min-height:1.5em;color:#444}");
            h.Append("</style></head><body oncontextmenu=\"return false\"><div class=\"box\"><h1>LCQC</h1><div class=\"sp\"></div><div id=\"s\">");
            h.Append(WebUtility.HtmlEncode(loadingStatus));
            h.Append("</div></div></body></html>");
            return h.ToString();
        }

        static string JsString(string s)
        {
            StringBuilder b = new StringBuilder("\"");
            foreach (char c in s ?? "")
            {
                if (c == '"' || c == '\\') b.Append('\\').Append(c);
                else if (c < 0x20 || c == '\u2028' || c == '\u2029' || c == '<') b.Append("\\u").Append(((int)c).ToString("x4"));
                else b.Append(c);
            }
            return b.Append('"').ToString();
        }
    }
}
