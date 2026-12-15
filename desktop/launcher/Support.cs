// Small helpers for the LCQC launcher: Win32 calls and the window/update settings file.
// C# 5 only (see LCQC-launcher.cs).

using System;
using System.Collections.Generic;
using System.Drawing;
using System.Globalization;
using System.IO;
using System.Net;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;
using Microsoft.Win32;

namespace LcqcDesktop
{
    // -------------------------------------------------------------------- Win32
    internal static class Native
    {
        internal const int ASFW_ANY = -1;
        internal const int SW_RESTORE = 9;
        internal const int WM_SYSCOMMAND = 0x0112, WM_QUERYENDSESSION = 0x0011, WM_ENDSESSION = 0x0016;
        internal const uint MF_STRING = 0x0, MF_UNCHECKED = 0x0, MF_BYCOMMAND = 0x0, MF_CHECKED = 0x8, MF_SEPARATOR = 0x800;
        const uint FLASHW_ALL = 3, FLASHW_TIMERNOFG = 12;

        [DllImport("user32.dll")] internal static extern bool AllowSetForegroundWindow(int dwProcessId);
        [DllImport("user32.dll")] internal static extern bool SetForegroundWindow(IntPtr hWnd);
        [DllImport("user32.dll")] internal static extern IntPtr GetForegroundWindow();
        [DllImport("user32.dll")] internal static extern bool ShowWindow(IntPtr hWnd, int nCmdShow);
        [DllImport("user32.dll")] internal static extern IntPtr GetSystemMenu(IntPtr hWnd, bool bRevert);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)]
        internal static extern bool AppendMenu(IntPtr hMenu, uint uFlags, UIntPtr uIDNewItem, string lpNewItem);
        [DllImport("user32.dll")] internal static extern uint CheckMenuItem(IntPtr hMenu, uint uIDCheckItem, uint uCheck);

        delegate bool EnumWindowsProc(IntPtr hWnd, IntPtr lParam);
        [DllImport("user32.dll")] static extern bool EnumThreadWindows(uint threadId, EnumWindowsProc fn, IntPtr lParam);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)] static extern int GetClassName(IntPtr hWnd, StringBuilder name, int max);
        [DllImport("user32.dll")] static extern bool IsWindowVisible(IntPtr hWnd);
        [DllImport("kernel32.dll")] static extern uint GetCurrentThreadId();

        // A message box (dialog class "#32770") shown by the calling (UI) thread, or IntPtr.Zero.
        internal static IntPtr MessageBoxOfThisThread()
        {
            IntPtr found = IntPtr.Zero;
            try
            {
                EnumThreadWindows(GetCurrentThreadId(), delegate(IntPtr h, IntPtr l)
                {
                    StringBuilder c = new StringBuilder(64);
                    if (IsWindowVisible(h) && GetClassName(h, c, c.Capacity) > 0 && c.ToString() == "#32770") { found = h; return false; }
                    return true;
                }, IntPtr.Zero);
            }
            catch { }
            return found;
        }

        // The 8.3 short form of an existing path (its long form when the volume keeps no short names), or null.
        [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
        static extern uint GetShortPathName(string longPath, StringBuilder shortPath, uint size);

        internal static string ShortPath(string path)
        {
            try
            {
                StringBuilder sb = new StringBuilder(1024);
                uint n = GetShortPathName(path, sb, (uint)sb.Capacity);
                return n > 0 && n < sb.Capacity ? sb.ToString() : null;
            }
            catch { return null; }
        }

        // ---- job object: R and every process it starts end with the launcher, however the launcher ends
        [StructLayout(LayoutKind.Sequential)]
        struct JOBOBJECT_BASIC_LIMIT_INFORMATION
        {
            public long PerProcessUserTimeLimit, PerJobUserTimeLimit;
            public uint LimitFlags;
            public UIntPtr MinimumWorkingSetSize, MaximumWorkingSetSize;
            public uint ActiveProcessLimit;
            public UIntPtr Affinity;
            public uint PriorityClass, SchedulingClass;
        }
        [StructLayout(LayoutKind.Sequential)]
        struct IO_COUNTERS { public ulong ReadOps, WriteOps, OtherOps, ReadBytes, WriteBytes, OtherBytes; }
        [StructLayout(LayoutKind.Sequential)]
        struct JOBOBJECT_EXTENDED_LIMIT_INFORMATION
        {
            public JOBOBJECT_BASIC_LIMIT_INFORMATION BasicLimitInformation;
            public IO_COUNTERS IoInfo;
            public UIntPtr ProcessMemoryLimit, JobMemoryLimit, PeakProcessMemoryUsed, PeakJobMemoryUsed;
        }
        const int JobObjectExtendedLimitInformation = 9;
        const uint JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE = 0x2000;
        [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] static extern IntPtr CreateJobObject(IntPtr attributes, string name);
        [DllImport("kernel32.dll", SetLastError = true)]
        static extern bool SetInformationJobObject(IntPtr job, int infoClass, ref JOBOBJECT_EXTENDED_LIMIT_INFORMATION info, uint size);
        [DllImport("kernel32.dll", SetLastError = true)] static extern bool AssignProcessToJobObject(IntPtr job, IntPtr process);
        [DllImport("kernel32.dll", SetLastError = true)] static extern bool TerminateJobObject(IntPtr job, uint exitCode);
        [DllImport("kernel32.dll", SetLastError = true)] static extern bool CloseHandle(IntPtr handle);

        // A job that kills its processes when its last handle closes. The launcher keeps the handle open until it
        // exits, so Windows closes it however the launcher ends (Task Manager, crash, sign-out). IntPtr.Zero on failure.
        internal static IntPtr CreateKillOnCloseJob()
        {
            IntPtr job = CreateJobObject(IntPtr.Zero, null);
            if (job == IntPtr.Zero) throw new System.ComponentModel.Win32Exception();
            JOBOBJECT_EXTENDED_LIMIT_INFORMATION info = new JOBOBJECT_EXTENDED_LIMIT_INFORMATION();
            info.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
            if (!SetInformationJobObject(job, JobObjectExtendedLimitInformation, ref info, (uint)Marshal.SizeOf(typeof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION))))
            {
                System.ComponentModel.Win32Exception ex = new System.ComponentModel.Win32Exception();
                CloseHandle(job);
                throw ex;
            }
            return job;
        }

        internal static void AssignToJob(IntPtr job, IntPtr process)
        {
            if (!AssignProcessToJobObject(job, process)) throw new System.ComponentModel.Win32Exception();
        }

        internal static bool TerminateJob(IntPtr job) { return job != IntPtr.Zero && TerminateJobObject(job, 1); }

        [StructLayout(LayoutKind.Sequential)]
        struct FLASHWINFO { public uint cbSize; public IntPtr hwnd; public uint dwFlags; public uint uCount; public uint dwTimeout; }
        [DllImport("user32.dll")] static extern bool FlashWindowEx(ref FLASHWINFO pwfi);

        // Flashes the taskbar button until the window comes to the front (used when Windows refuses to activate it).
        internal static void Flash(IntPtr hwnd)
        {
            try
            {
                FLASHWINFO f = new FLASHWINFO();
                f.cbSize = (uint)Marshal.SizeOf(typeof(FLASHWINFO));
                f.hwnd = hwnd; f.dwFlags = FLASHW_ALL | FLASHW_TIMERNOFG; f.uCount = uint.MaxValue; f.dwTimeout = 0;
                FlashWindowEx(ref f);
            }
            catch { }
        }
    }

    // -------------------------------------------------------------------- settings file
    // <dataDir>\settings.ini: window position/size, update-check preference and the update notice the user dismissed.
    // Plain key=value lines; unknown keys are ignored, so older/newer launchers can share the file.
    internal sealed class UserSettings
    {
        readonly string path;
        public Rectangle Bounds = Rectangle.Empty;   // normal (restored) window bounds in screen pixels; Empty = default
        public bool Maximized;
        public bool AutoUpdateCheck = true;
        public string DismissedVersion = "";

        UserSettings(string path) { this.path = path; }

        public static UserSettings Load(string path)
        {
            UserSettings s = new UserSettings(path);
            try
            {
                if (!File.Exists(path)) return s;
                foreach (string raw in File.ReadAllLines(path, Encoding.UTF8))
                {
                    string line = raw.Trim();
                    int eq = line.IndexOf('=');
                    if (line.StartsWith("#") || eq <= 0) continue;
                    string k = line.Substring(0, eq).Trim(), v = line.Substring(eq + 1).Trim();
                    if (k == "window")
                    {
                        string[] p = v.Split(',');
                        int x, y, w, h;
                        if (p.Length == 4 && Int(p[0], out x) && Int(p[1], out y) && Int(p[2], out w) && Int(p[3], out h) && w > 0 && h > 0)
                            s.Bounds = new Rectangle(x, y, w, h);
                    }
                    else if (k == "maximized") s.Maximized = v == "1" || v.Equals("true", StringComparison.OrdinalIgnoreCase);
                    else if (k == "autoUpdateCheck") s.AutoUpdateCheck = !(v == "0" || v.Equals("false", StringComparison.OrdinalIgnoreCase));
                    else if (k == "dismissedVersion") s.DismissedVersion = v;
                }
            }
            catch (Exception ex) { Launcher.Log("Could not read " + path + ": " + ex.Message); }
            return s;
        }

        static bool Int(string s, out int v) { return int.TryParse(s.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out v); }

        // Never throws: a settings file that cannot be written must not break the app.
        public void Save()
        {
            try
            {
                StringBuilder sb = new StringBuilder();
                sb.AppendLine("# LCQC desktop settings (written by LCQC.exe)");
                if (!Bounds.IsEmpty)
                    sb.AppendLine(string.Format(CultureInfo.InvariantCulture, "window={0},{1},{2},{3}", Bounds.X, Bounds.Y, Bounds.Width, Bounds.Height));
                sb.AppendLine("maximized=" + (Maximized ? "1" : "0"));
                sb.AppendLine("autoUpdateCheck=" + (AutoUpdateCheck ? "1" : "0"));
                sb.AppendLine("dismissedVersion=" + (DismissedVersion ?? "").Replace("\r", "").Replace("\n", ""));
                // Write a temp file and swap it in, so a crash or a full disk never leaves half a file behind.
                string tmp = path + ".tmp";
                File.WriteAllText(tmp, sb.ToString(), new UTF8Encoding(false));
                if (File.Exists(path)) File.Replace(tmp, path, null);
                else File.Move(tmp, path);
            }
            catch (Exception ex) { Launcher.Log("Could not save " + path + ": " + ex.Message); }
        }
    }
}
