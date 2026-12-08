// موتور حالت سریع: اجرای accoreconsole.exe (بدون پنجره) با افزونهٔ P2PCore.dll
// سازگار با C# 5.
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Text;
using System.Reflection;
using System.Security.Cryptography;
using System.Threading;

namespace Dwg2PdfPortable
{
    // ساخت افزونه (P2PCore.dll) روی همین کامپیوتر از کد جاسازی‌شده در exe، با DLLهای خود AutoCAD
    static class PluginBuilder
    {
        public static byte[] Res(string name)
        {
            try
            {
                using (Stream st = Assembly.GetExecutingAssembly().GetManifestResourceStream(name))
                {
                    if (st == null) return null;
                    using (MemoryStream ms = new MemoryStream())
                    {
                        st.CopyTo(ms);
                        return ms.ToArray();
                    }
                }
            }
            catch (Exception) { return null; }
        }

        // فایل LISP کنار exe اولویت دارد؛ وگرنه از نسخهٔ جاسازی‌شده در Data\lsp استخراج می‌شود
        public static string LispPath(string fileName, string resName)
        {
            string beside = Path.Combine(AppDomain.CurrentDomain.BaseDirectory, fileName);
            if (File.Exists(beside)) return beside;
            byte[] data = Res(resName);
            if (data == null) return beside;
            string dir = Path.Combine(Settings.DataDir, "lsp");
            Directory.CreateDirectory(dir);
            string p = Path.Combine(dir, fileName);
            File.WriteAllBytes(p, data);
            return p;
        }

        static string Csc()
        {
            string w = Environment.GetEnvironmentVariable("WINDIR") ?? @"C:\Windows";
            string a = Path.Combine(w, @"Microsoft.NET\Framework64\v4.0.30319\csc.exe");
            if (File.Exists(a)) return a;
            string b = Path.Combine(w, @"Microsoft.NET\Framework\v4.0.30319\csc.exe");
            return File.Exists(b) ? b : null;
        }

        // null = آماده است؛ در غیر این صورت متن خطا
        public static string Ensure(string acadDir, string dll)
        {
            string a = Path.Combine(acadDir, "AcCoreMgd.dll");
            string b = Path.Combine(acadDir, "AcDbMgd.dll");
            if (!File.Exists(a) || !File.Exists(b))
                return "فایل‌های AcCoreMgd.dll و AcDbMgd.dll در پوشهٔ AutoCAD پیدا نشد:\n" + acadDir;
            byte[] src = Res("Plugin.cs");
            if (src == null)
                return File.Exists(dll) ? null : "کد افزونه داخل برنامه نیست و P2PCore.dll هم وجود ندارد.";

            string key;
            using (MD5 md5 = MD5.Create())
            {
                FileInfo fi = new FileInfo(a);
                key = BitConverter.ToString(md5.ComputeHash(src)) + "|" + a + "|" + fi.Length + "|" + fi.LastWriteTimeUtc.Ticks;
            }
            string keyFile = dll + ".key";
            try
            {
                if (File.Exists(dll) && File.Exists(keyFile) && File.ReadAllText(keyFile, Encoding.UTF8) == key) return null;
            }
            catch (Exception) { }

            string csc = Csc();
            if (csc == null) return "کامپایلر .NET Framework 4 (csc.exe) در ویندوز پیدا نشد.";
            Directory.CreateDirectory(Path.GetDirectoryName(dll));
            string srcFile = Path.Combine(Path.GetDirectoryName(dll), "P2PCore.cs");
            File.WriteAllBytes(srcFile, src);
            try { if (File.Exists(dll)) File.Delete(dll); } catch (Exception) { }
            string args = "/nologo /target:library /optimize+ /codepage:65001 /out:\"" + dll + "\" /r:\"" + a + "\" /r:\"" + b +
                          "\" /r:System.dll /r:System.Core.dll \"" + srcFile + "\"";
            ProcessStartInfo psi = new ProcessStartInfo(csc, args);
            psi.UseShellExecute = false;
            psi.CreateNoWindow = true;
            psi.RedirectStandardOutput = true;
            psi.RedirectStandardError = true;
            string output;
            using (Process p = Process.Start(psi))
            {
                string o = p.StandardOutput.ReadToEnd();
                string e = p.StandardError.ReadToEnd();
                p.WaitForExit(120000);
                output = o + e;
            }
            if (!File.Exists(dll))
            {
                try
                {
                    Directory.CreateDirectory(Settings.LogDir);
                    File.WriteAllText(Path.Combine(Settings.LogDir, "plugin-build.txt"), output, Encoding.UTF8);
                }
                catch (Exception) { }
                if (output.Length > 1500) output = output.Substring(0, 1500);
                return "ساخت افزونه با خطا روبه‌رو شد (متن کامل در Data\\logs\\plugin-build.txt):\n\n" + output;
            }
            try { File.WriteAllText(keyFile, key, Encoding.UTF8); } catch (Exception) { }
            return null;
        }
    }

    class RunResult
    {
        public bool Started;
        public bool TimedOut;
        public bool Cancelled;
        public bool Crashed;
        public int ExitCode = -1;
        public string Output = "";
    }

    class FastEngine
    {
        readonly Settings S;
        readonly Action<string> Log;
        readonly string core, plugin, runDir;
        volatile bool cancel;
        readonly List<Process> live = new List<Process>();
        Action<int, double, string> prog;
        int curIdx, total;

        const int TimeoutSingle = 20 * 60 * 1000;
        const int TimeoutModel = 5 * 60 * 1000;
        const int TimeoutPublish = 15 * 60 * 1000;

        public FastEngine(Settings s, Action<string> log, string coreExe, string pluginDll, string run)
        {
            S = s; Log = log; core = coreExe; plugin = pluginDll; runDir = run;
        }

        public void Cancel()
        {
            cancel = true;
            lock (live)
            {
                foreach (Process p in live)
                {
                    try { if (!p.HasExited) p.Kill(); } catch (Exception) { }
                }
            }
        }

        // مرحلهٔ ۱..۴ و کسر پیشرفت همین پوشه → درصد آن مرحله روی همهٔ پوشه‌ها
        void St(int stage, double f, string txt)
        {
            if (prog != null && total > 0) prog(stage, Math.Min(1.0, (curIdx + f) / total), txt);
        }

        // ------------------------------------------------------------ همهٔ پوشه‌ها
        public int RunAll(List<Job> list, Action<int, double, string> progress)
        {
            prog = progress;
            total = list.Count;
            int ok = 0;
            for (int i = 0; i < list.Count && !cancel; i++)
            {
                curIdx = i;
                Job j = list[i];
                Log("— پوشه " + (i + 1) + " از " + list.Count + ":  " + j.Folder);
                St(1, 0, (i + 1) + " / " + total + " پوشه");
                bool r = false;
                DateTime t0 = DateTime.Now;
                try
                {
                    r = j.Count == 1 ? RunSingle(j, i) : RunMulti(j, i);
                }
                catch (Exception ex)
                {
                    Log("  ✗ خطا: " + ex.Message);
                }
                double sec = (DateTime.Now - t0).TotalSeconds;
                if (r) { ok++; Log("✓ " + j.Expected + "   (" + sec.ToString("0.0", CultureInfo.InvariantCulture) + " ثانیه)"); }
                else Log("✗ PDF ساخته نشد: " + j.Folder);
                for (int sg = 1; sg <= 4; sg++) St(sg, 1, (i + 1) + " / " + total + " پوشه");
            }
            return ok;
        }

        // ------------------------------------------------------------ ابزارها
        static bool AnsiSafe(string s)
        {
            try
            {
                Encoding e = Encoding.Default;
                return e.GetString(e.GetBytes(s)) == s;
            }
            catch (Exception) { return false; }
        }

        static int NameGroup(string n)
        {
            if (n.Length == 0) return 1;
            foreach (char c in n) { if (c < '0' || c > '9') return 1; }
            return 0;
        }

        // نام‌های کاملاً عددی به‌صورت عددی (و اول)، بقیه به‌صورت متنی
        static int CmpName(string a, string b)
        {
            string na = Path.GetFileNameWithoutExtension(a), nb = Path.GetFileNameWithoutExtension(b);
            int ga = NameGroup(na), gb = NameGroup(nb);
            if (ga != gb) return ga.CompareTo(gb);
            if (ga == 0)
            {
                string ta = na.TrimStart('0'), tb = nb.TrimStart('0');
                if (ta.Length != tb.Length) return ta.Length.CompareTo(tb.Length);
                int c = string.CompareOrdinal(ta, tb);
                if (c != 0) return c;
            }
            return string.Compare(na, nb, StringComparison.OrdinalIgnoreCase);
        }

        static void WriteLines(string path, string[] lines, Encoding enc)
        {
            File.WriteAllText(path, string.Join("\r\n", lines) + "\r\n", enc);
        }

        static List<string> ReadStatus(string path)
        {
            List<string> r = new List<string>();
            try
            {
                if (File.Exists(path))
                {
                    foreach (string l in File.ReadAllLines(path, Encoding.UTF8))
                        if (l.Trim().Length > 0) r.Add(l.Trim());
                }
            }
            catch (Exception) { }
            return r;
        }

        static string Starts(List<string> st, string prefix)
        {
            foreach (string s in st) { if (s.StartsWith(prefix, StringComparison.Ordinal)) return s; }
            return null;
        }

        static int CountStarts(List<string> st, string prefix)
        {
            int n = 0;
            foreach (string s in st) { if (s.StartsWith(prefix, StringComparison.Ordinal)) n++; }
            return n;
        }

        string PluginForScript(string dir)
        {
            if (AnsiSafe(plugin)) return plugin;
            string dst = Path.Combine(dir, "P2PCore.dll");
            File.Copy(plugin, dst, true);
            return dst;
        }

        // خطوط ابتدایی هر اسکریپت: بدون پنجرهٔ فایل، بدون ECHO، بدون پلات پس‌زمینه، بارگذاری افزونه
        static List<string> ScriptHead(string dll, bool withPlugin)
        {
            List<string> l = new List<string>();
            l.Add("_.FILEDIA"); l.Add("0");
            l.Add("_.CMDECHO"); l.Add("0");
            l.Add("_.BACKGROUNDPLOT"); l.Add("0");
            if (withPlugin)
            {
                l.Add("_.SETVAR"); l.Add("SECURELOAD"); l.Add("0");
                l.Add("_.NETLOAD"); l.Add("\"" + dll + "\"");
            }
            return l;
        }

        void SaveTranscript(string tag, string text)
        {
            try
            {
                Directory.CreateDirectory(Settings.LogDir);
                string f = Path.Combine(Settings.LogDir, "fast-" + tag + "-" + DateTime.Now.ToString("yyyyMMdd-HHmmss") + ".txt");
                File.WriteAllText(f, text, Encoding.UTF8);
                Log("  گزارش کامل accoreconsole: " + f);
            }
            catch (Exception) { }
        }

        // ------------------------------------------------------------ اجرای accoreconsole
        RunResult Exec(string dwg, string scr, string jobFile, int timeoutMs)
        {
            RunResult rr = new RunResult();
            string args = (dwg != null ? "/i \"" + dwg + "\" " : "") + "/s \"" + scr + "\" /l en-US";
            ProcessStartInfo psi = new ProcessStartInfo(core, args);
            psi.UseShellExecute = false;
            psi.CreateNoWindow = true;
            psi.RedirectStandardOutput = true;
            psi.RedirectStandardError = true;
            psi.RedirectStandardInput = true;
            psi.WorkingDirectory = Path.GetDirectoryName(core);
            psi.EnvironmentVariables["P2P_JOB"] = jobFile;

            StringBuilder sb = new StringBuilder();
            Process p = new Process();
            p.StartInfo = psi;
            p.OutputDataReceived += delegate (object s, DataReceivedEventArgs e)
            {
                if (e.Data != null) lock (sb) { sb.AppendLine(e.Data); }
            };
            p.ErrorDataReceived += delegate (object s, DataReceivedEventArgs e)
            {
                if (e.Data != null) lock (sb) { sb.AppendLine(e.Data); }
            };
            try { p.Start(); }
            catch (Exception ex)
            {
                rr.Output = "Start failed: " + ex.Message;
                return rr;
            }
            rr.Started = true;
            lock (live) { live.Add(p); }
            try { p.StandardInput.Close(); } catch (Exception) { }
            p.BeginOutputReadLine();
            p.BeginErrorReadLine();

            DateTime end = DateTime.Now.AddMilliseconds(timeoutMs);
            while (!p.WaitForExit(500))
            {
                if (cancel) { rr.Cancelled = true; break; }
                if (DateTime.Now > end) { rr.TimedOut = true; break; }
                // پنجرهٔ گزارش خطای Autodesk (کرش) باز شده؟ پردازش بسته شود
                try
                {
                    Process[] sd = Process.GetProcessesByName("senddmp");
                    if (sd.Length > 0)
                    {
                        rr.Crashed = true;
                        foreach (Process sp in sd) { try { sp.Kill(); } catch (Exception) { } }
                        break;
                    }
                }
                catch (Exception) { }
            }
            if (rr.Cancelled || rr.TimedOut || rr.Crashed)
            {
                try { if (!p.HasExited) p.Kill(); } catch (Exception) { }
            }
            try { p.WaitForExit(5000); } catch (Exception) { }
            try { rr.ExitCode = p.HasExited ? p.ExitCode : -1; } catch (Exception) { }
            lock (live) { live.Remove(p); }
            lock (sb) { rr.Output = sb.ToString(); }
            try { p.Dispose(); } catch (Exception) { }
            return rr;
        }

        // کاور (Word/Excel کنار DWG) به ابتدای PDF اضافه شود
        void ApplyCovers(Job j, string pdf, string dir)
        {
            if (j.Covers == null || j.Covers.Length == 0) return;
            Log("  کاور: " + j.Covers.Length + " فایل Word/Excel");
            CoverBuilder.Apply(j.Covers, pdf, Path.Combine(dir, "cover"), Log);
        }

        // ------------------------------------------------------------ تحویل PDF
        static void Deliver(string tmpPdf, string finalPdf)
        {
            if (File.Exists(finalPdf))
            {
                try { File.Copy(finalPdf, finalPdf + ".bak", true); } catch (Exception) { }
            }
            File.Copy(tmpPdf, finalPdf, true);
        }

        static string DsdText(string dsd)
        {
            try { return "\r\n\r\n===== DSD =====\r\n" + (File.Exists(dsd) ? File.ReadAllText(dsd, Encoding.Default) : "(DSD file does not exist)"); }
            catch (Exception) { return ""; }
        }

        static bool PdfOk(string f)
        {
            try { return File.Exists(f) && new FileInfo(f).Length > 0; } catch (Exception) { return false; }
        }

        // ------------------------------------------------------------ پوشهٔ تک‌فایلی (یک یا چند کادر)
        bool RunSingle(Job j, int idx)
        {
            string dwg = j.Dwgs[0];
            string dir = Path.Combine(runDir, "s" + idx.ToString(CultureInfo.InvariantCulture));
            Directory.CreateDirectory(dir);

            // همیشه روی نسخهٔ کار پردازش می‌شود؛ فایل اصلی فقط وقتی (Layout ساخته شده) به‌روز می‌شود
            string work = Path.Combine(dir, "w.dwg");
            File.Copy(dwg, work, true);
            bool copied = true;
            string tmpPdf = Path.Combine(dir, "out.pdf");
            string dsd = Path.Combine(dir, "job.dsd");
            string status = Path.Combine(dir, "status.txt");
            string jobf = Path.Combine(dir, "job.txt");
            string scr = Path.Combine(dir, "run.scr");

            WriteLines(jobf, new string[] {
                "mode=single", "paper=" + S.Paper, "ctb=monochrome.ctb", "purge=" + (S.Purge ? "1" : "0"), "zoom=" + (S.ZoomExt ? "1" : "0"),
                "dsd=" + dsd, "pdf=" + tmpPdf, "status=" + status }, new UTF8Encoding(false));

            List<string> sc = ScriptHead(PluginForScript(dir), true);
            sc.Add("P2PPREP");
            sc.Add("_.ZOOM"); sc.Add("_E");
            sc.Add("_.QSAVE");
            sc.Add("_.QUIT");
            WriteLines(scr, sc.ToArray(), Encoding.Default);

            St(1, 0.1, null);
            RunResult rr = Exec(work, scr, jobf, TimeoutSingle);
            St(1, 1, null);
            List<string> st = ReadStatus(status);

            string m = Starts(st, "METHOD ");
            string pg = Starts(st, "PAGES ");
            if (m != null) Log("  روش تشخیص کادر: " + m.Substring(7));
            if (pg != null) Log("  تعداد صفحه: " + pg.Substring(6));
            if (Starts(st, "MODEL-DIRECT") != null) Log("  یک کادر در Model: PDF مستقیم از Model (بدون ساخت Layout)");
            int built = CountStarts(st, "BUILT"), reused = CountStarts(st, "REUSED"), removed = CountStarts(st, "REMOVED");
            if (built + reused > 0)
                Log("  Layout: " + built + " ساخته شد، " + reused + " موجودِ صحیح استفاده شد" + (removed > 0 ? "، " + removed + " اضافه حذف شد" : ""));

            string err = Starts(st, "ERROR");
            bool prepOk = Starts(st, "DSD-OK") != null && err == null;
            if (err != null) Log("  ✗ " + err);
            else if (!prepOk) Log("  ✗ آماده‌سازی Layoutها کامل نشد (افزونه اجرا نشد؟).");
            if (rr.TimedOut) Log("  ✗ زمان اجرا تمام شد (بیش از ۲۰ دقیقه).");
            if (rr.Crashed)
            {
                string stg = null;
                foreach (string x in st) { if (x.StartsWith("STAGE ", StringComparison.Ordinal)) stg = x; }
                Log("  ✗ AutoCAD هنگام اجرا بسته شد (کرش)" + (stg != null ? " — آخرین مرحله: " + stg.Substring(6) : "") + ".");
            }
            if (rr.Cancelled) return false;

            // نشست دوم: هر Layout با دستور واقعی ZOOM Extents و ذخیره (فقط وقتی Layout داریم)
            string out2 = "";
            string layoutsCopy = Path.Combine(dir, "w_layouts.dwg");
            bool haveLayouts = false;
            if (prepOk)
            {
                List<string> lnames = new List<string>();
                foreach (string x in st)
                {
                    if (x.StartsWith("BUILT ", StringComparison.Ordinal) || x.StartsWith("REUSED ", StringComparison.Ordinal))
                        lnames.Add(x.Substring(x.IndexOf(' ') + 1).Trim());
                }
                if (lnames.Count > 0)
                {
                    List<string> s2 = ScriptHead(null, false);
                    foreach (string ln in lnames)
                    {
                        s2.Add("_.-LAYOUT"); s2.Add("_S"); s2.Add(ln);
                        s2.Add("_.ZOOM"); s2.Add("_E");
                    }
                    s2.Add("_.-LAYOUT"); s2.Add("_S"); s2.Add("Model");
                    s2.Add("_.QSAVE");
                    s2.Add("_.QUIT");
                    St(2, 0.1, null);
                    string scr2 = Path.Combine(dir, "run2.scr");
                    WriteLines(scr2, s2.ToArray(), Encoding.Default);
                    RunResult rr2 = Exec(work, scr2, jobf, TimeoutSingle);
                    out2 = "\r\n===== SESSION 2 =====\r\n" + rr2.Output;
                    if (rr2.TimedOut) Log("  ✗ زمان اجرا تمام شد (نشست دوم).");
                    if (rr2.Crashed) Log("  ✗ AutoCAD در نشست دوم (Zoom) بسته شد.");
                    if (rr2.Cancelled) return false;
                    // نسخهٔ Layoutدار (بدون تغییر رنگ) برای به‌روزرسانی فایل اصلی
                    try { File.Copy(work, layoutsCopy, true); haveLayouts = true; } catch (Exception) { }
                }
                // نشست سوم: همهٔ رنگ‌ها روی نسخهٔ کار تک‌رنگ می‌شود (فایل اصلی دست نمی‌خورد) و PDF ساخته می‌شود
                List<string> s3 = ScriptHead(PluginForScript(dir), true);
                if (lnames.Count > 0)
                {
                    s3.Add("P2PMONO");
                    s3.Add("_.QSAVE");
                }
                s3.Add("_.-PUBLISH");
                s3.Add(dsd);
                s3.Add("_.QUIT");
                St(2, 0.5, null);
                string scr3 = Path.Combine(dir, "run3.scr");
                WriteLines(scr3, s3.ToArray(), Encoding.Default);
                RunResult rr3 = Exec(work, scr3, jobf, TimeoutSingle);
                out2 += "\r\n===== SESSION 3 =====\r\n" + rr3.Output;
                if (rr3.TimedOut) Log("  ✗ زمان اجرا تمام شد (ساخت PDF).");
                if (rr3.Crashed) Log("  ✗ AutoCAD هنگام ساخت PDF بسته شد.");
                if (rr3.Cancelled) return false;
            }

            bool ok = prepOk && PdfOk(tmpPdf);
            if (prepOk && !ok) Log("  ✗ -PUBLISH فایل PDF نساخت.");
            if (!ok)
            {
                SaveTranscript("s" + idx.ToString(CultureInfo.InvariantCulture), rr.Output + out2 + "\r\n===== STATUS =====\r\n" + string.Join("\r\n", st.ToArray()) + DsdText(dsd));
                return false;
            }
            if (copied && Starts(st, "MODEL-DIRECT") == null && haveLayouts && File.Exists(layoutsCopy))
            {
                try { File.Copy(layoutsCopy, dwg, true); } catch (Exception ex) { Log("  ! کپی DWG ذخیره‌شده به مبدأ ناموفق: " + ex.Message); }
            }
            St(2, 1, null);
            St(3, 0.2, null);
            ApplyCovers(j, tmpPdf, dir);
            St(3, 1, null);
            St(4, 0.5, null);
            Deliver(tmpPdf, j.Expected);
            return true;
        }

        // ------------------------------------------------------------ پوشهٔ چندفایلی: یک PDF ترکیبی
        bool PrepModel(string work, string dir, int i, string dll)
        {
            string tag = "m" + i.ToString(CultureInfo.InvariantCulture);
            string status = Path.Combine(dir, tag + ".status.txt");
            string jobf = Path.Combine(dir, tag + ".job.txt");
            string scr = Path.Combine(dir, tag + ".scr");
            WriteLines(jobf, new string[] { "mode=model", "paper=" + S.Paper, "ctb=monochrome.ctb", "purge=" + (S.Purge ? "1" : "0"), "status=" + status },
                new UTF8Encoding(false));
            List<string> sc = ScriptHead(dll, true);
            sc.Add("P2PMODEL");
            sc.Add("_.ZOOM"); sc.Add("_E");
            sc.Add("_.QSAVE");
            sc.Add("_.QUIT");
            WriteLines(scr, sc.ToArray(), Encoding.Default);
            RunResult rr = Exec(work, scr, jobf, TimeoutModel);
            List<string> st = ReadStatus(status);
            bool ok = Starts(st, "MODEL-OK") != null && Starts(st, "ERROR") == null && !rr.TimedOut && !rr.Crashed;
            if (!ok)
            {
                string err = Starts(st, "ERROR");
                Log("  ✗ آماده‌سازی " + Path.GetFileName(work) + (err != null ? ": " + err : (rr.TimedOut ? ": زمان تمام شد" : "")));
                SaveTranscript(tag, rr.Output);
            }
            return ok;
        }

        static void WriteDsd(string dsd, List<string> dwgs, string pdf)
        {
            StringBuilder sb = new StringBuilder();
            sb.AppendLine("[DWF6Version]");
            sb.AppendLine("Ver=1");
            sb.AppendLine("[DWF6MinorVersion]");
            sb.AppendLine("MinorVer=1");
            foreach (string d in dwgs)
            {
                sb.AppendLine("[DWF6Sheet:" + Path.GetFileNameWithoutExtension(d) + "-Model]");
                sb.AppendLine("DWG=" + d);
                sb.AppendLine("Layout=Model");
                sb.AppendLine("Setup=");
                sb.AppendLine("OriginalSheetPath=" + d);
                sb.AppendLine("Has Plot Port=0");
                sb.AppendLine("Has3DDWF=0");
            }
            sb.AppendLine("[Target]");
            sb.AppendLine("Type=6");
            sb.AppendLine("DWF=" + pdf);
            sb.AppendLine("OUT=" + Path.GetDirectoryName(pdf) + "\\");
            sb.AppendLine("PWD=");
            sb.AppendLine("[PdfOptions]");
            sb.AppendLine("IncludeHyperlinks=FALSE");
            sb.AppendLine("CreateBookmarks=FALSE");
            sb.AppendLine("CaptureFontsInDocument=TRUE");
            sb.AppendLine("ConvertTextToGeometry=FALSE");
            sb.AppendLine("[AutoCAD Block Data]");
            sb.AppendLine("IncludeBlockInfo=0");
            sb.AppendLine("BlockTmplFilePath=");
            sb.AppendLine("BlockTmplFileName=");
            File.WriteAllText(dsd, sb.ToString(), Encoding.Default);
        }

        bool RunMulti(Job j, int idx)
        {
            string dir = Path.Combine(runDir, "m" + idx.ToString(CultureInfo.InvariantCulture));
            Directory.CreateDirectory(dir);

            List<string> dwgs = new List<string>(j.Dwgs);
            dwgs.Sort(CmpName);
            List<string> work = new List<string>();
            // فایل‌های اصلی دست نمی‌خورند: همه روی نسخهٔ کار آماده و PDF می‌شوند
            for (int i = 0; i < dwgs.Count; i++)
            {
                string w = Path.Combine(dir, "w" + i.ToString("000", CultureInfo.InvariantCulture) + ".dwg");
                File.Copy(dwgs[i], w, true);
                work.Add(w);
            }
            string dll = PluginForScript(dir);

            // ۱) آماده‌سازی Model هر فایل (موازی)
            int par = Math.Max(1, Math.Min(S.Parallel, work.Count));
            int next = 0, done = 0, bad = 0;
            object lk = new object();
            List<Thread> ts = new List<Thread>();
            for (int t = 0; t < par; t++)
            {
                Thread th = new Thread(delegate ()
                {
                    while (true)
                    {
                        int i;
                        lock (lk)
                        {
                            if (next >= work.Count || cancel) return;
                            i = next++;
                        }
                        bool r = false;
                        try { r = PrepModel(work[i], dir, i, dll); }
                        catch (Exception ex) { Log("  ✗ " + ex.Message); }
                        int d;
                        lock (lk) { done++; if (!r) bad++; d = done; }
                        St(1, (double)d / work.Count, "آماده‌سازی " + d + " / " + work.Count);
                    }
                });
                th.IsBackground = true;
                ts.Add(th);
                th.Start();
            }
            foreach (Thread th in ts) th.Join();
            if (cancel) return false;
            Log("  آماده‌سازی: " + (work.Count - bad) + " از " + work.Count + " فایل موفق");
            if (bad > 0)
            {
                Log("  PDF ترکیبی ساخته نمی‌شود چون برخی فایل‌ها آماده نشدند.");
                return false;
            }

            // ۲) یک نشست -PUBLISH برای همهٔ برگه‌ها
            St(1, 1, "ساخت PDF ترکیبی");
            St(2, 0.15, null);
            string dsd = Path.Combine(dir, "all.dsd");
            string tmpPdf = Path.Combine(dir, "combined.pdf");
            string scr = Path.Combine(dir, "publish.scr");
            string jobf = Path.Combine(dir, "publish.job.txt");
            WriteLines(jobf, new string[] { "mode=publish" }, new UTF8Encoding(false));
            WriteDsd(dsd, work, tmpPdf);
            List<string> sc = ScriptHead(dll, false);
            sc.Add("_.-PUBLISH");
            sc.Add(dsd);
            sc.Add("_.QUIT");
            WriteLines(scr, sc.ToArray(), Encoding.Default);
            RunResult rr = Exec(work[0], scr, jobf, TimeoutPublish);
            if (rr.TimedOut) Log("  ✗ زمان ساخت PDF تمام شد.");
            if (cancel) return false;
            if (!PdfOk(tmpPdf))
            {
                Log("  ✗ -PUBLISH فایل PDF نساخت.");
                SaveTranscript("p" + idx.ToString(CultureInfo.InvariantCulture), rr.Output + DsdText(dsd));
                return false;
            }
            St(2, 1, null);
            St(3, 0.2, null);
            ApplyCovers(j, tmpPdf, dir);
            St(3, 1, null);
            St(4, 0.5, null);
            Deliver(tmpPdf, j.Expected);
            return true;
        }
    }
}
