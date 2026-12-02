// LCQC desktop launcher: "is a newer version available?" check.
//
// Compiled together with the other desktop/launcher/*.cs files by desktop/build_desktop.R, with the C# compiler
// that ships with Windows (.NET Framework 4.x). That compiler only understands C# 5, so: no $"..." interpolation,
// no ?. operator, no nameof, no expression-bodied members, no out var.
//
// UpdateChecker.CheckAsync never throws and never blocks its caller: the request runs on a background thread and
// onResult is called exactly once, on a background thread (the caller marshals to the UI thread).
//
// Feed formats (BuildInfo.UpdateUrl):
//   * GitHub "latest release" JSON (https://api.github.com/repos/<owner>/<repo>/releases/latest): tag_name and
//     html_url. GitHub answers 404 while the repository has no published release: that means "no update".
//   * a simple JSON file:  {"version": "0.9.1", "url": "https://example.org/download"}
// No JSON library is referenced, so the few fields are read by a small depth-aware scanner whose string tokens
// are matched by a Regex. Only TOP-LEVEL members count: GitHub's JSON also has author.html_url and
// assets[].url, and the release notes ("body") may quote JSON, none of which must be mistaken for the fields.

using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Net;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;
using Microsoft.Win32;

namespace LcqcDesktop
{
    internal sealed class UpdateResult
    {
        public bool Ok;               // the check worked (also true when Skipped); false = see Error
        public bool Skipped;          // throttled: a network check already succeeded in the last 24 h (Newer = false)
        public bool Newer;            // LatestVersion is newer than the running version
        public string LatestVersion;  // e.g. "0.9.1" (a leading "v" removed); null when unknown or no release yet
        public string PageUrl;        // http(s) page to open for the download; null when unknown
        public string Error;          // one line of English for the log; show it under a translated sentence
    }

    internal static class UpdateChecker
    {
        const int TimeoutMs = 10000;                // connect + response headers, and each read
        const int HardLimitMs = TimeoutMs + 5000;   // DNS and proxy auto-detection are not covered by TimeoutMs
        const int MaxBytes = 4 * 1024 * 1024;       // a GitHub release JSON is ~5-50 KB
        const int Tls12 = 3072, Tls13 = 12288;      // SecurityProtocolType values (C# 5 / .NET 4.0 lack the names)
        static readonly TimeSpan Interval = TimeSpan.FromHours(24);
        static readonly object stateLock = new object();
        static readonly object tlsLock = new object();
        static bool tls13Added, tls13Dropped;       // guarded by tlsLock

        // \G anchors each match at the scanner position. The unrolled form [^"\\]*(?:\\.[^"\\]*)* consumes escaped
        // quotes (\") inside a string without backtracking, even in a long release-notes body.
        static readonly Regex StringToken = new Regex("\\G\"([^\"\\\\]*(?:\\\\.[^\"\\\\]*)*)\"", RegexOptions.Singleline);
        static readonly Regex LiteralToken = new Regex("\\G(?:true|false|null|-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?)");
        static readonly Regex VersionCore = new Regex("^[0-9]+(?:\\.[0-9]+)*");   // [0-9], not \d: no Unicode digits
        static readonly Regex SuffixToken = new Regex("[0-9]+|[^0-9.+_ \\-]+");
        static readonly Regex GitHubReleasesPath = new Regex("^/repos/([A-Za-z0-9_.-]+)/([A-Za-z0-9_.-]+)/releases(?:/|$)");

        // Never throws. Runs the HTTP request on a background thread and invokes onResult on THAT thread.
        // force=false: at most one network check per 24 h (UTC timestamp in stateFile); a throttled call returns
        // Ok = true, Skipped = true. A forced check ignores the timestamp. Every successful network check
        // (including GitHub's "no release yet") updates it.
        public static void CheckAsync(string currentVersion, string feedUrl, string downloadUrlOverride, string stateFile,
                                      bool force, Action<UpdateResult> onResult)
        {
            Job job = new Job(onResult);
            try
            {
                // Whatever happens below, the caller gets an answer after HardLimitMs: a hung DNS lookup or WPAD proxy
                // discovery must not leave a manual "Check for updates" waiting forever.
                job.Watchdog = new System.Threading.Timer(delegate(object s) { job.TimedOut(); }, null, HardLimitMs, Timeout.Infinite);
                Thread t = new Thread(delegate()
                {
                    UpdateResult r;
                    try { r = Run(job, currentVersion, feedUrl, downloadUrlOverride, stateFile, force); }
                    catch (Exception ex) { r = Fail("update check failed: " + OneLine(ex.Message)); }
                    job.Deliver(r);
                });
                t.IsBackground = true;   // never keeps the launcher alive after the user quits
                t.Name = "LCQC update check";
                t.Start();
            }
            catch (Exception ex)
            {
                // Only if no thread could be created; then the callback runs on the caller's thread.
                job.Deliver(Fail("could not start the update check: " + OneLine(ex.Message)));
            }
        }

        // Numeric dotted compare: <0 when a is older than b, 0 when equal, >0 when newer. A leading v/V is ignored and
        // missing parts are 0 ("1.2" == "1.2.0"); a suffix (1.2.0-beta, 1.2.0rc1) is a pre-release of that version, so
        // it sorts below 1.2.0 itself. A string with no version number in it sorts below every real version, so a
        // garbled feed can never announce an update.
        public static int CompareVersions(string a, string b)
        {
            string coreA, sufA, coreB, sufB;
            SplitVersion(a, out coreA, out sufA);
            SplitVersion(b, out coreB, out sufB);
            if (coreA == null || coreB == null) return coreA == null ? (coreB == null ? 0 : -1) : 1;

            string[] pa = coreA.Split('.'), pb = coreB.Split('.');
            for (int i = 0; i < Math.Max(pa.Length, pb.Length); i++)
            {
                int c = CompareDigits(i < pa.Length ? pa[i] : "0", i < pb.Length ? pb[i] : "0");
                if (c != 0) return c;
            }
            if (sufA.Length == 0 || sufB.Length == 0) return sufA.Length == 0 ? (sufB.Length == 0 ? 0 : 1) : -1;
            return CompareSuffixes(sufA, sufB);
        }

        // ---------------------------------------------------------------------------------------- the check itself

        static UpdateResult Run(Job job, string currentVersion, string feedUrl, string downloadUrlOverride,
                                string stateFile, bool force)
        {
            string f = feedUrl == null ? "" : feedUrl.Trim();
            if (f.Length == 0) return Fail("update checks are disabled in this build (no update feed)");
            Uri feed;
            if (!Uri.TryCreate(f, UriKind.Absolute, out feed) || !FeedAllowed(feed))
                return Fail("the update feed must be an https:// address: " + OneLine(f));

            if (!force && CheckedRecently(stateFile))
            {
                UpdateResult skipped = new UpdateResult();
                skipped.Ok = true;
                skipped.Skipped = true;
                return skipped;
            }

            string body;
            try { body = FetchWithTlsFallback(job, feed, currentVersion); }
            catch (FeedException ex) { return Fail(ex.Message); }
            catch (WebException ex)
            {
                if (ex.Status == WebExceptionStatus.RequestCanceled) return Fail("the update check timed out");
                return Fail("could not reach the update server: " + OneLine(ex.Message));
            }

            UpdateResult r;
            if (body == null)
            {
                // GitHub 404: the repository has no published release yet.
                r = new UpdateResult();
                r.Ok = true;
                r.PageUrl = PickPageUrl(downloadUrlOverride, null, feed.AbsoluteUri);
            }
            else r = ParseFeed(body, currentVersion, downloadUrlOverride, feed.AbsoluteUri);

            if (r.Ok) MarkChecked(stateFile);
            return r;
        }

        // Turns a feed document into a result (internal so the scratch test can feed it hand-made JSON).
        internal static UpdateResult ParseFeed(string json, string currentVersion, string downloadUrlOverride, string feedUrl)
        {
            Dictionary<string, string> top = ReadTopLevel(json);
            if (top == null) return Fail("the update feed is not a JSON object");

            string version, page;
            if (top.ContainsKey("tag_name"))
            {
                // GitHub release. Its top-level "url" is the API address, not a page for people.
                version = Get(top, "tag_name");
                page = Get(top, "html_url");
            }
            else
            {
                version = Get(top, "version");
                page = Get(top, "url");
                if (page == null) page = Get(top, "html_url");
            }
            version = CleanVersion(version);
            if (version == null) return Fail("the update feed has no version (tag_name or version)");

            UpdateResult r = new UpdateResult();
            r.Ok = true;
            r.LatestVersion = version;
            // /releases/latest never returns drafts or pre-releases; the flags are honoured in case UpdateUrl points at
            // another GitHub endpoint (e.g. /releases/tags/<tag>).
            bool preRelease = Get(top, "draft") == "true" || Get(top, "prerelease") == "true";
            r.Newer = !preRelease && CompareVersions(version, currentVersion) > 0;
            r.PageUrl = PickPageUrl(downloadUrlOverride, page, feedUrl);
            return r;
        }

        static string FetchWithTlsFallback(Job job, Uri feed, string currentVersion)
        {
            try { return Fetch(job, feed, currentVersion); }
            catch (WebException ex)
            {
                // TLS 1.3 is only switched on where Windows supports it; if a handshake still fails (a TLS-inspecting
                // proxy, a policy that disables it), retry once with TLS 1.2 before reporting an error.
                bool tlsFailure = ex.Status == WebExceptionStatus.SecureChannelFailure || ex.Status == WebExceptionStatus.SendFailure;
                if (!tlsFailure || !DropTls13() || job.IsDelivered) throw;
                return Fetch(job, feed, currentVersion);
            }
        }

        // Returns the response text, or null when GitHub says the repository has no release (404).
        static string Fetch(Job job, Uri feed, string currentVersion)
        {
            // Before WebRequest.Create: a request keeps the TLS versions in force when it was created (tested: setting
            // them after Create still failed the GitHub handshake with "Could not create SSL/TLS secure channel").
            if (feed.Scheme == Uri.UriSchemeHttps) EnsureModernTls();
            WebRequest req = WebRequest.Create(feed);
            req.Timeout = TimeoutMs;
            HttpWebRequest http = req as HttpWebRequest;
            if (http != null)
            {
                http.ReadWriteTimeout = TimeoutMs;
                http.UserAgent = "LCQC-desktop/" + (string.IsNullOrEmpty(currentVersion) ? "unknown" : currentVersion);
                http.Accept = "application/vnd.github+json, application/json;q=0.9, */*;q=0.5";
                http.AutomaticDecompression = DecompressionMethods.GZip | DecompressionMethods.Deflate;
                http.AllowAutoRedirect = true;
                http.MaximumAutomaticRedirections = 5;
                http.KeepAlive = false;   // a single request: do not leave a pooled connection open
                http.Proxy = SystemProxy();
            }
            job.Request = req;
            try
            {
                using (WebResponse resp = req.GetResponse())
                {
                    if (http != null && feed.Scheme == Uri.UriSchemeHttps &&
                        resp.ResponseUri != null && resp.ResponseUri.Scheme != Uri.UriSchemeHttps)
                        throw new FeedException("the update feed redirected to an insecure (http) address");
                    return ReadBody(resp);
                }
            }
            catch (WebException ex)
            {
                HttpWebResponse r = ex.Response as HttpWebResponse;
                if (r == null) throw;   // no HTTP answer at all (DNS, proxy, TLS, timeout): reported by Run
                try
                {
                    int code = (int)r.StatusCode;
                    if (code == 404 && IsGitHubApi(feed)) return null;
                    if (code == 403 && r.Headers["X-RateLimit-Remaining"] == "0")
                        throw new FeedException("the GitHub API rate limit for this network has been reached; try again in an hour");
                    throw new FeedException("the update server answered HTTP " + code + " " + OneLine(r.StatusDescription));
                }
                finally { r.Close(); }
            }
            finally { job.Request = null; }
        }

        static string ReadBody(WebResponse resp)
        {
            if (resp.ContentLength > MaxBytes) throw new FeedException("the update feed is unexpectedly large");
            using (Stream s = resp.GetResponseStream())
            using (MemoryStream ms = new MemoryStream())
            {
                byte[] buf = new byte[16384];
                int n;
                while ((n = s.Read(buf, 0, buf.Length)) > 0)
                {
                    ms.Write(buf, 0, n);
                    if (ms.Length > MaxBytes) throw new FeedException("the update feed is unexpectedly large");
                }
                return Encoding.UTF8.GetString(ms.ToArray());   // a UTF-8 BOM survives as U+FEFF; the scanner skips it
            }
        }

        static bool FeedAllowed(Uri u)
        {
            // https only: the feed decides which download page is offered. file:// (a local or intranet file) and
            // plain http to this PC are allowed for testing.
            if (u.Scheme == Uri.UriSchemeHttps || u.Scheme == Uri.UriSchemeFile) return true;
            return u.Scheme == Uri.UriSchemeHttp && u.IsLoopback;
        }

        static bool IsGitHubApi(Uri u)
        {
            return string.Equals(u.Host, "api.github.com", StringComparison.OrdinalIgnoreCase);
        }

        static IWebProxy SystemProxy()
        {
            try
            {
                // The Windows (Internet Options) proxy, including PAC scripts/WPAD, authenticated with the Windows login
                // so NTLM/Kerberos corporate proxies work without asking for a password.
                IWebProxy p = WebRequest.GetSystemWebProxy();
                p.Credentials = CredentialCache.DefaultCredentials;
                return p;
            }
            catch { return WebRequest.DefaultWebProxy; }
        }

        // The launcher has no TargetFramework attribute, so .NET runs it with the 4.0 defaults (SSL 3 + TLS 1.0),
        // which api.github.com refuses. Add TLS 1.2, and TLS 1.3 where Windows supports it. SystemDefault (0) is left
        // alone: Windows then negotiates the best version itself. The setting is process-wide; the launcher's own
        // localhost polling is plain http and unaffected.
        static void EnsureModernTls()
        {
            lock (tlsLock)
            {
                try
                {
                    int cur = (int)ServicePointManager.SecurityProtocol;
                    if (cur == 0) return;
                    if ((cur & Tls12) == 0)
                    {
                        cur |= Tls12;
                        ServicePointManager.SecurityProtocol = (SecurityProtocolType)cur;
                    }
                    if ((cur & Tls13) == 0 && !tls13Dropped && WindowsHasTls13())
                    {
                        try
                        {
                            ServicePointManager.SecurityProtocol = (SecurityProtocolType)(cur | Tls13);
                            tls13Added = true;
                        }
                        catch (NotSupportedException) { }   // .NET Framework older than 4.8 does not know TLS 1.3
                    }
                }
                catch { }
            }
        }

        static bool DropTls13()
        {
            lock (tlsLock)
            {
                if (!tls13Added) return false;
                try { ServicePointManager.SecurityProtocol = (SecurityProtocolType)((int)ServicePointManager.SecurityProtocol & ~Tls13); }
                catch { return false; }
                tls13Added = false;
                tls13Dropped = true;
                return true;
            }
        }

        static bool WindowsHasTls13()
        {
            // Client TLS 1.3 in Windows' TLS stack: Windows 11 (build 22000) and Server 2022 (20348) onwards.
            // Environment.OSVersion is unreliable (it depends on the exe's manifest), so read the build number.
            try
            {
                using (RegistryKey k = Registry.LocalMachine.OpenSubKey("SOFTWARE\\Microsoft\\Windows NT\\CurrentVersion"))
                {
                    int build;
                    return k != null && int.TryParse(Convert.ToString(k.GetValue("CurrentBuildNumber"), CultureInfo.InvariantCulture),
                                                     NumberStyles.Integer, CultureInfo.InvariantCulture, out build) && build >= 20348;
                }
            }
            catch { return false; }
        }

        // ------------------------------------------------------------------------------------------ throttle state

        static bool CheckedRecently(string stateFile)
        {
            if (string.IsNullOrEmpty(stateFile)) return false;
            try
            {
                if (!File.Exists(stateFile)) return false;
                string s = File.ReadAllText(stateFile).Trim();
                int nl = s.IndexOfAny(new char[] { '\r', '\n' });
                if (nl >= 0) s = s.Substring(0, nl);
                DateTime last;
                if (!DateTime.TryParse(s, CultureInfo.InvariantCulture,
                                       DateTimeStyles.AdjustToUniversal | DateTimeStyles.AssumeUniversal, out last))
                    return false;   // damaged file: check now, the next success rewrites it
                DateTime now = DateTime.UtcNow;
                // A timestamp in the future means the clock was changed: check rather than stay silent for days.
                if (last > now.AddMinutes(5)) return false;
                return now - last < Interval;
            }
            catch { return false; }
        }

        static void MarkChecked(string stateFile)
        {
            if (string.IsNullOrEmpty(stateFile)) return;
            lock (stateLock)
            {
                try
                {
                    string dir = Path.GetDirectoryName(stateFile);
                    if (!string.IsNullOrEmpty(dir)) Directory.CreateDirectory(dir);
                    // A torn or unreadable file only means the next start checks again, so no atomic replace is needed.
                    File.WriteAllText(stateFile, DateTime.UtcNow.ToString("o", CultureInfo.InvariantCulture) + Environment.NewLine);
                }
                catch { }
            }
        }

        // ------------------------------------------------------------------------------------------- JSON scanning

        // Top-level members of a JSON object whose values are strings (unescaped) or literals (true/false/numbers as
        // written; null as null). Members holding objects/arrays are skipped. Returns null if json is not an object.
        internal static Dictionary<string, string> ReadTopLevel(string json)
        {
            if (json == null) return null;
            Dictionary<string, string> members = new Dictionary<string, string>(StringComparer.Ordinal);
            int i = SkipSpace(json, 0), n = json.Length, depth = 0;
            if (i >= n || json[i] != '{') return null;
            string key = null;   // top-level member whose value comes next

            while (i < n)
            {
                char c = json[i];
                if (c == '"')
                {
                    Match m = StringToken.Match(json, i);
                    if (!m.Success) return null;   // unterminated string
                    i += m.Length;
                    if (depth != 1) continue;
                    int j = SkipSpace(json, i);
                    if (j < n && json[j] == ':') { key = Unescape(m.Groups[1].Value); i = j + 1; }   // a member name
                    else if (key != null) { members[key] = Unescape(m.Groups[1].Value); key = null; }
                }
                else if (c == '{' || c == '[')
                {
                    if (depth == 1) key = null;   // the value is an object/array: not needed
                    depth++;
                    i++;
                }
                else if (c == '}' || c == ']')
                {
                    depth--;
                    i++;
                    if (depth == 0) return members;   // anything after the top-level object is ignored
                }
                else if (depth == 1 && key != null && !IsSpace(c) && c != ',')
                {
                    Match m = LiteralToken.Match(json, i);
                    if (!m.Success) return null;
                    members[key] = m.Value == "null" ? null : m.Value;
                    key = null;
                    i += m.Length;
                }
                else i++;
            }
            return null;   // the top-level object never closed
        }

        static bool IsSpace(char c) { return char.IsWhiteSpace(c) || c == '\uFEFF'; }

        static int SkipSpace(string s, int i)
        {
            while (i < s.Length && IsSpace(s[i])) i++;
            return i;
        }

        static string Unescape(string s)
        {
            if (s.IndexOf('\\') < 0) return s;
            StringBuilder sb = new StringBuilder(s.Length);
            for (int i = 0; i < s.Length; i++)
            {
                char c = s[i];
                if (c != '\\' || i + 1 >= s.Length) { sb.Append(c); continue; }
                char e = s[++i];
                int code;
                switch (e)
                {
                    case 'b': sb.Append('\b'); break;
                    case 'f': sb.Append('\f'); break;
                    case 'n': sb.Append('\n'); break;
                    case 'r': sb.Append('\r'); break;
                    case 't': sb.Append('\t'); break;
                    case 'u':
                        if (i + 4 < s.Length && int.TryParse(s.Substring(i + 1, 4), NumberStyles.AllowHexSpecifier,
                                                             CultureInfo.InvariantCulture, out code))
                        {
                            sb.Append((char)code);   // surrogate pairs arrive as two \u escapes and stay a pair
                            i += 4;
                        }
                        else sb.Append(e);
                        break;
                    default: sb.Append(e); break;   // \"  \\  \/ (and anything unknown): the character itself
                }
            }
            return sb.ToString();
        }

        static string Get(Dictionary<string, string> d, string key)
        {
            string v;
            return d.TryGetValue(key, out v) ? v : null;
        }

        // ----------------------------------------------------------------------------------------- small helpers

        // Only http(s) pages are ever offered to open (never javascript:, file:, or a program).
        static string PickPageUrl(string downloadUrlOverride, string feedPage, string feedUrl)
        {
            string u = HttpUrl(downloadUrlOverride);
            if (u != null) return u;
            u = HttpUrl(feedPage);
            if (u != null) return u;
            // A GitHub feed without a usable html_url (or with no release yet): its releases page.
            Uri feed;
            if (feedUrl == null || !Uri.TryCreate(feedUrl, UriKind.Absolute, out feed) || !IsGitHubApi(feed)) return null;
            Match m = GitHubReleasesPath.Match(feed.AbsolutePath);
            return m.Success ? "https://github.com/" + m.Groups[1].Value + "/" + m.Groups[2].Value + "/releases" : null;
        }

        static string HttpUrl(string s)
        {
            if (s == null) return null;
            s = s.Trim();
            Uri u;
            if (s.Length == 0 || !Uri.TryCreate(s, UriKind.Absolute, out u)) return null;
            if (u.Scheme != Uri.UriSchemeHttps && u.Scheme != Uri.UriSchemeHttp) return null;
            if (u.Host.Length == 0 || u.UserInfo.Length > 0) return null;
            return u.AbsoluteUri;
        }

        static string CleanVersion(string v)
        {
            if (v == null) return null;
            v = v.Trim();
            if (v.Length > 1 && (v[0] == 'v' || v[0] == 'V') && v[1] >= '0' && v[1] <= '9') v = v.Substring(1);
            if (v.Length == 0) return null;
            return v.Length > 64 ? v.Substring(0, 64) : v;
        }

        static void SplitVersion(string v, out string core, out string suffix)
        {
            core = null;
            suffix = "";
            if (v == null) return;
            v = v.Trim();
            if (v.Length > 0 && (v[0] == 'v' || v[0] == 'V')) v = v.Substring(1);
            Match m = VersionCore.Match(v);
            if (!m.Success) return;
            core = m.Value;
            // "1.2.3." or "1.2.3-" carry no real suffix; "1.2.3-beta.2" -> "beta.2"
            suffix = v.Substring(m.Length).Trim().TrimStart('-', '.', '+', '_').Trim();
        }

        // Digit strings of any length (no overflow): fewer significant digits = smaller.
        static int CompareDigits(string x, string y)
        {
            x = x.TrimStart('0');
            y = y.TrimStart('0');
            if (x.Length != y.Length) return x.Length < y.Length ? -1 : 1;
            return Math.Sign(string.CompareOrdinal(x, y));
        }

        // Pre-release suffixes, SemVer-style: compared token by token (runs of digits numerically, so rc10 > rc2;
        // words case-insensitively, so alpha < beta < rc); a number sorts before a word; fewer tokens sort first.
        static int CompareSuffixes(string x, string y)
        {
            MatchCollection tx = SuffixToken.Matches(x), ty = SuffixToken.Matches(y);
            for (int i = 0; i < Math.Min(tx.Count, ty.Count); i++)
            {
                string a = tx[i].Value, b = ty[i].Value;
                bool na = a[0] >= '0' && a[0] <= '9', nb = b[0] >= '0' && b[0] <= '9';
                int c;
                if (na && nb) c = CompareDigits(a, b);
                else if (na != nb) c = na ? -1 : 1;
                else c = Math.Sign(string.Compare(a, b, StringComparison.OrdinalIgnoreCase));
                if (c != 0) return c;
            }
            return Math.Sign(tx.Count - ty.Count);
        }

        static UpdateResult Fail(string error)
        {
            UpdateResult r = new UpdateResult();
            r.Ok = false;
            r.Error = error;
            return r;
        }

        static string OneLine(string s)
        {
            if (s == null) return "";
            s = Regex.Replace(s, "\\s+", " ").Trim();
            return s.Length > 300 ? s.Substring(0, 300) + "..." : s;
        }

        // A message meant for the log as-is (as opposed to a WebException, which Run prefixes).
        sealed class FeedException : Exception
        {
            public FeedException(string message) : base(message) { }
        }

        // One check: delivers exactly one result, from the worker or (after HardLimitMs) from the watchdog.
        sealed class Job
        {
            readonly Action<UpdateResult> callback;
            int delivered;                  // 0 until onResult has been called (Interlocked: worker vs watchdog)
            volatile WebRequest request;    // the request in flight, so the watchdog can abort it
            internal System.Threading.Timer Watchdog;   // referenced here so it is not garbage-collected early

            internal Job(Action<UpdateResult> onResult) { callback = onResult; }

            internal WebRequest Request { set { request = value; } }
            internal bool IsDelivered { get { return Thread.VolatileRead(ref delivered) != 0; } }

            internal void TimedOut()
            {
                WebRequest r = request;
                if (r != null) { try { r.Abort(); } catch { } }
                Deliver(Fail("the update check timed out"));
            }

            internal void Deliver(UpdateResult result)
            {
                if (Interlocked.Exchange(ref delivered, 1) != 0) return;
                System.Threading.Timer w = Watchdog;
                if (w != null) { try { w.Dispose(); } catch { } }
                if (callback == null) return;
                // An exception escaping a background thread would terminate the whole launcher.
                try { callback(result); } catch { }
            }
        }
    }
}
