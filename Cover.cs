// کاور: تبدیل فایل‌های Word/Excel کنار DWG به PDF و چسباندن صفحه‌هایشان به ابتدای PDF ساخته‌شده.
// ادغام PDF با کد خودِ برنامه انجام می‌شود (بدون کتابخانهٔ بیرونی). سازگار با C# 5.
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.IO.Compression;
using System.Reflection;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.RegularExpressions;

namespace Dwg2PdfPortable
{
    // ============================================================ تبدیل Office به PDF و اعمال کاور
    static class CoverBuilder
    {
        static readonly string[] Exts = new string[] { ".docx", ".doc", ".docm", ".xlsx", ".xls", ".xlsm" };

        public static string[] Find(string dir)
        {
            List<string> l = new List<string>();
            try
            {
                foreach (string f in Directory.GetFiles(dir))
                {
                    string n = Path.GetFileName(f);
                    if (n.StartsWith("~$", StringComparison.Ordinal)) continue;
                    string e = Path.GetExtension(f).ToLowerInvariant();
                    if (Array.IndexOf(Exts, e) >= 0) l.Add(f);
                }
            }
            catch (Exception) { }
            l.Sort(StringComparer.OrdinalIgnoreCase);
            return l.ToArray();
        }

        // کاورها را به ابتدای pdf اضافه می‌کند (فایل pdf در جا جایگزین می‌شود). true = انجام شد
        public static bool Apply(string[] covers, string pdf, string tmpDir, Action<string> log)
        {
            if (covers == null || covers.Length == 0) return true;
            try
            {
                Directory.CreateDirectory(tmpDir);
                List<string> parts = new List<string>();
                for (int i = 0; i < covers.Length; i++)
                {
                    string dst = Path.Combine(tmpDir, "cover" + i.ToString(CultureInfo.InvariantCulture) + ".pdf");
                    if (ToPdf(covers[i], dst, tmpDir, i, log) && File.Exists(dst)) parts.Add(dst);
                    else log("  ✗ تبدیل کاور ناموفق: " + Path.GetFileName(covers[i]));
                }
                if (parts.Count == 0) return false;
                parts.Add(pdf);
                string merged = Path.Combine(tmpDir, "merged.pdf");
                PdfMerge.Merge(parts, merged);
                File.Copy(merged, pdf, true);
                log("  ✓ کاور اضافه شد: " + (parts.Count - 1) + " فایل");
                return true;
            }
            catch (Exception ex)
            {
                log("  ✗ افزودن کاور ناموفق: " + ex.Message);
                return false;
            }
        }

        // ---------------------------------------------------- COM با Late Binding (بدون ارجاع به Office)
        static object Get(object o, string n)
        {
            return o.GetType().InvokeMember(n, BindingFlags.GetProperty, null, o, null);
        }

        static void Set(object o, string n, object v)
        {
            o.GetType().InvokeMember(n, BindingFlags.SetProperty, null, o, new object[] { v });
        }

        static object Call(object o, string n, params object[] a)
        {
            return o.GetType().InvokeMember(n, BindingFlags.InvokeMethod, null, o, a);
        }

        static void Release(object o)
        {
            try { if (o != null && Marshal.IsComObject(o)) Marshal.ReleaseComObject(o); } catch (Exception) { }
        }

        static bool ToPdf(string src, string dst, string tmpDir, int idx, Action<string> log)
        {
            string ext = Path.GetExtension(src).ToLowerInvariant();
            bool word = ext.StartsWith(".doc", StringComparison.Ordinal);
            string err = null;
            try
            {
                if (File.Exists(dst)) File.Delete(dst);
                if (word) { if (WordToPdf(src, dst, out err)) return true; }
                else { if (ExcelToPdf(src, dst, out err)) return true; }
            }
            catch (Exception ex) { err = ex.Message; }
            if (err != null) log("  ! Office: " + err);
            return LibreToPdf(src, dst, tmpDir, idx, log);
        }

        static bool WordToPdf(string src, string dst, out string err)
        {
            err = null;
            Type t = Type.GetTypeFromProgID("Word.Application");
            if (t == null) { err = "Word نصب نیست"; return false; }
            object app = null, docs = null, doc = null;
            try
            {
                app = Activator.CreateInstance(t);
                try { Set(app, "Visible", false); } catch (Exception) { }
                try { Set(app, "DisplayAlerts", 0); } catch (Exception) { }
                docs = Get(app, "Documents");
                doc = Call(docs, "Open", src, false, true, false);
                Call(doc, "ExportAsFixedFormat", dst, 17);
                return File.Exists(dst);
            }
            catch (Exception ex)
            {
                err = ex.InnerException != null ? ex.InnerException.Message : ex.Message;
                return false;
            }
            finally
            {
                try { if (doc != null) Call(doc, "Close", 0); } catch (Exception) { }
                try { if (app != null) Call(app, "Quit", 0); } catch (Exception) { }
                Release(doc); Release(docs); Release(app);
            }
        }

        static bool ExcelToPdf(string src, string dst, out string err)
        {
            err = null;
            Type t = Type.GetTypeFromProgID("Excel.Application");
            if (t == null) { err = "Excel نصب نیست"; return false; }
            object app = null, wbs = null, wb = null;
            try
            {
                app = Activator.CreateInstance(t);
                try { Set(app, "Visible", false); } catch (Exception) { }
                try { Set(app, "DisplayAlerts", false); } catch (Exception) { }
                wbs = Get(app, "Workbooks");
                wb = Call(wbs, "Open", src, 0, true);
                Call(wb, "ExportAsFixedFormat", 0, dst);
                return File.Exists(dst);
            }
            catch (Exception ex)
            {
                err = ex.InnerException != null ? ex.InnerException.Message : ex.Message;
                return false;
            }
            finally
            {
                try { if (wb != null) Call(wb, "Close", false); } catch (Exception) { }
                try { if (app != null) Call(app, "Quit"); } catch (Exception) { }
                Release(wb); Release(wbs); Release(app);
            }
        }

        static bool LibreToPdf(string src, string dst, string tmpDir, int idx, Action<string> log)
        {
            string exe = null;
            string[] roots = new string[] {
                Environment.GetEnvironmentVariable("ProgramFiles"),
                Environment.GetEnvironmentVariable("ProgramFiles(x86)"),
                Environment.GetEnvironmentVariable("ProgramW6432") };
            foreach (string r in roots)
            {
                if (string.IsNullOrEmpty(r)) continue;
                string p = Path.Combine(r, @"LibreOffice\program\soffice.exe");
                if (File.Exists(p)) { exe = p; break; }
            }
            if (exe == null) return false;
            try
            {
                string od = Path.Combine(tmpDir, "lo" + idx.ToString(CultureInfo.InvariantCulture));
                Directory.CreateDirectory(od);
                ProcessStartInfo psi = new ProcessStartInfo(exe,
                    "--headless --convert-to pdf --outdir \"" + od + "\" \"" + src + "\"");
                psi.UseShellExecute = false;
                psi.CreateNoWindow = true;
                using (Process p = Process.Start(psi))
                {
                    if (!p.WaitForExit(180000)) { try { p.Kill(); } catch (Exception) { } return false; }
                }
                string o = Path.Combine(od, Path.GetFileNameWithoutExtension(src) + ".pdf");
                if (!File.Exists(o)) return false;
                File.Copy(o, dst, true);
                return true;
            }
            catch (Exception ex)
            {
                log("  ! LibreOffice: " + ex.Message);
                return false;
            }
        }
    }

    // ============================================================ ادغام PDF (بدون کتابخانه)
    class PdfObj
    {
        public string Dict;    // برای شیء استریم‌دار
        public byte[] Data;    // دادهٔ استریم (null = بدون استریم)
        public string Text;    // متن شیء بدون استریم
        public bool IsStream { get { return Data != null; } }
        public string Body { get { return IsStream ? Dict : Text; } }
    }

    class PageRef
    {
        public int Num;
        public Dictionary<string, string> Inh;
    }

    static class PdfParse
    {
        static readonly Regex RefRx = new Regex(@"\G\d+\s+\d+\s+R(?![A-Za-z0-9])", RegexOptions.Compiled);

        static bool IsWs(char c) { return c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '\f' || c == '\0'; }
        static bool IsDelim(char c) { return "()<>[]{}/%".IndexOf(c) >= 0; }

        static int SkipWs(string t, int i)
        {
            while (i < t.Length)
            {
                if (IsWs(t[i])) i++;
                else if (t[i] == '%') { while (i < t.Length && t[i] != '\n' && t[i] != '\r') i++; }
                else break;
            }
            return i;
        }

        static int NameEnd(string t, int i)
        {
            while (i < t.Length && !IsWs(t[i]) && !IsDelim(t[i])) i++;
            return i;
        }

        static int StringEnd(string t, int i)
        {
            int depth = 0;
            while (i < t.Length)
            {
                char c = t[i];
                if (c == '\\') { i += 2; continue; }
                if (c == '(') depth++;
                else if (c == ')') { depth--; if (depth == 0) return i + 1; }
                i++;
            }
            return t.Length;
        }

        static bool At(string t, int i, string s)
        {
            return i + s.Length <= t.Length && string.CompareOrdinal(t, i, s, 0, s.Length) == 0;
        }

        static int ValueEnd(string t, int i)
        {
            if (i >= t.Length) return i;
            char c = t[i];
            if (At(t, i, "<<"))
            {
                int depth = 0;
                while (i < t.Length)
                {
                    if (t[i] == '(') { i = StringEnd(t, i); continue; }
                    if (At(t, i, "<<")) { depth++; i += 2; continue; }
                    if (At(t, i, ">>")) { depth--; i += 2; if (depth == 0) return i; continue; }
                    if (t[i] == '<') { int g = t.IndexOf('>', i); i = g < 0 ? t.Length : g + 1; continue; }
                    i++;
                }
                return t.Length;
            }
            if (c == '[')
            {
                int depth = 0;
                while (i < t.Length)
                {
                    char d = t[i];
                    if (d == '(') { i = StringEnd(t, i); continue; }
                    if (At(t, i, "<<")) { i = ValueEnd(t, i); continue; }
                    if (d == '<') { int g = t.IndexOf('>', i); i = g < 0 ? t.Length : g + 1; continue; }
                    if (d == '[') depth++;
                    else if (d == ']') { depth--; if (depth == 0) return i + 1; }
                    i++;
                }
                return t.Length;
            }
            if (c == '(') return StringEnd(t, i);
            if (c == '<') { int g = t.IndexOf('>', i); return g < 0 ? t.Length : g + 1; }
            if (c == '/') return NameEnd(t, i + 1);
            Match m = RefRx.Match(t, i);
            if (m.Success) return i + m.Length;
            int e = i;
            while (e < t.Length && !IsWs(t[e]) && !IsDelim(t[e])) e++;
            return e == i ? i + 1 : e;
        }

        // کلید → متن خام مقدار (برای اولین << ... >> در متن)
        public static Dictionary<string, string> Dict(string t)
        {
            Dictionary<string, string> r = new Dictionary<string, string>();
            int i = t.IndexOf("<<", StringComparison.Ordinal);
            if (i < 0) return r;
            i += 2;
            while (true)
            {
                i = SkipWs(t, i);
                if (i >= t.Length || t[i] == '>') break;
                if (t[i] != '/') { i++; continue; }
                int ks = i + 1;
                i = NameEnd(t, ks);
                string key = t.Substring(ks, i - ks);
                i = SkipWs(t, i);
                int vs = i;
                i = ValueEnd(t, i);
                r[key] = t.Substring(vs, i - vs).Trim();
            }
            return r;
        }
    }

    class PdfSrc
    {
        static readonly Encoding L1 = Encoding.GetEncoding(28591);
        static readonly Regex ObjRx = new Regex(@"(?<![0-9])(\d+)\s+(\d+)\s+obj\b", RegexOptions.Compiled);
        static readonly Regex RootRx = new Regex(@"/Root\s+(\d+)\s+\d+\s+R", RegexOptions.Compiled);
        static readonly Regex LenRx = new Regex(@"/Length\s+(\d+)\b(?!\s+\d+\s+R)", RegexOptions.Compiled);
        static readonly Regex KidRx = new Regex(@"(\d+)\s+\d+\s+R", RegexOptions.Compiled);

        public Dictionary<int, PdfObj> Objs = new Dictionary<int, PdfObj>();
        public HashSet<int> PagesNodes = new HashSet<int>();
        public int Root = -1;

        static int FindStream(string s, int start, int limit)
        {
            int k = s.IndexOf("stream", start, StringComparison.Ordinal);
            while (k >= 0)
            {
                if (limit >= 0 && k >= limit) return -1;
                bool isEnd = k >= 3 && string.CompareOrdinal(s, k - 3, "end", 0, 3) == 0;
                bool eol = (k + 6 < s.Length) && (s[k + 6] == '\n' || s[k + 6] == '\r');
                if (!isEnd && eol) return k;
                k = s.IndexOf("stream", k + 6, StringComparison.Ordinal);
            }
            return -1;
        }

        static byte[] Inflate(byte[] d)
        {
            using (MemoryStream ms = new MemoryStream(d, 2, d.Length - 2))
            using (DeflateStream ds = new DeflateStream(ms, CompressionMode.Decompress))
            using (MemoryStream o = new MemoryStream())
            {
                ds.CopyTo(o);
                return o.ToArray();
            }
        }

        public static PdfSrc Load(string path)
        {
            byte[] b = File.ReadAllBytes(path);
            string s = L1.GetString(b);
            PdfSrc d = new PdfSrc();
            List<int> objStms = new List<int>();
            int pos = 0;
            while (pos < s.Length)
            {
                Match m = ObjRx.Match(s, pos);
                if (!m.Success) break;
                int num = int.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture);
                int start = m.Index + m.Length;
                int e = s.IndexOf("endobj", start, StringComparison.Ordinal);
                int k = FindStream(s, start, e);
                PdfObj o = new PdfObj();
                int next;
                if (k >= 0)
                {
                    o.Dict = s.Substring(start, k - start);
                    int ds = k + 6;
                    if (ds < s.Length && s[ds] == '\r') ds++;
                    if (ds < s.Length && s[ds] == '\n') ds++;
                    int de = -1;
                    Match lm = LenRx.Match(o.Dict);
                    if (lm.Success)
                    {
                        long len = long.Parse(lm.Groups[1].Value, CultureInfo.InvariantCulture);
                        long cand = ds + len;
                        if (cand <= s.Length)
                        {
                            int t = (int)cand;
                            while (t < s.Length && (s[t] == '\r' || s[t] == '\n' || s[t] == ' ')) t++;
                            if (string.CompareOrdinal(s, t, "endstream", 0, 9) == 0) de = (int)cand;
                        }
                    }
                    if (de < 0)
                    {
                        int ei = s.IndexOf("endstream", ds, StringComparison.Ordinal);
                        if (ei < 0) ei = s.Length;
                        de = ei;
                        int trim = 0;
                        while (trim < 2 && de > ds && (s[de - 1] == '\n' || s[de - 1] == '\r')) { de--; trim++; }
                    }
                    o.Data = new byte[de - ds];
                    Array.Copy(b, ds, o.Data, 0, de - ds);
                    int e2 = s.IndexOf("endobj", de, StringComparison.Ordinal);
                    next = e2 < 0 ? s.Length : e2 + 6;
                    if (o.Dict.IndexOf("/ObjStm", StringComparison.Ordinal) >= 0) objStms.Add(num);
                }
                else
                {
                    int end = e < 0 ? s.Length : e;
                    o.Text = s.Substring(start, end - start).Trim();
                    next = e < 0 ? s.Length : e + 6;
                }
                d.Objs[num] = o;
                pos = next;
            }

            // شیءهای داخل ObjStm
            foreach (int sn in objStms)
            {
                try
                {
                    PdfObj so = d.Objs[sn];
                    byte[] raw = so.Data;
                    if (so.Dict.IndexOf("Flate", StringComparison.Ordinal) >= 0) raw = Inflate(raw);
                    string txt = L1.GetString(raw);
                    Dictionary<string, string> dd = PdfParse.Dict(so.Dict);
                    int n = int.Parse(dd["N"], CultureInfo.InvariantCulture);
                    int first = int.Parse(dd["First"], CultureInfo.InvariantCulture);
                    string[] hd = txt.Substring(0, first).Split(new char[] { ' ', '\r', '\n', '\t' }, StringSplitOptions.RemoveEmptyEntries);
                    for (int i = 0; i < n; i++)
                    {
                        int on = int.Parse(hd[2 * i], CultureInfo.InvariantCulture);
                        int off = int.Parse(hd[2 * i + 1], CultureInfo.InvariantCulture);
                        int endOff = (i + 1 < n) ? int.Parse(hd[2 * i + 3], CultureInfo.InvariantCulture) : txt.Length - first;
                        if (d.Objs.ContainsKey(on)) continue;
                        PdfObj co = new PdfObj();
                        co.Text = txt.Substring(first + off, endOff - off).Trim();
                        d.Objs[on] = co;
                    }
                }
                catch (Exception) { }
            }

            MatchCollection rm = RootRx.Matches(s);
            if (rm.Count > 0) d.Root = int.Parse(rm[rm.Count - 1].Groups[1].Value, CultureInfo.InvariantCulture);
            return d;
        }

        public List<PageRef> Pages()
        {
            List<PageRef> res = new List<PageRef>();
            if (Root < 0 || !Objs.ContainsKey(Root)) throw new Exception("PDF بدون Catalog قابل خواندن نیست");
            Dictionary<string, string> cat = PdfParse.Dict(Objs[Root].Body);
            string pv;
            if (!cat.TryGetValue("Pages", out pv)) throw new Exception("PDF بدون Pages");
            Match m = KidRx.Match(pv);
            if (!m.Success) throw new Exception("Pages نامعتبر");
            Walk(int.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture), new Dictionary<string, string>(), res, 0);
            return res;
        }

        static readonly string[] InhKeys = new string[] { "Resources", "MediaBox", "CropBox", "Rotate" };

        void Walk(int num, Dictionary<string, string> inh, List<PageRef> res, int depth)
        {
            PdfObj o;
            if (depth > 40 || !Objs.TryGetValue(num, out o)) return;
            Dictionary<string, string> d = PdfParse.Dict(o.Body);
            string kids;
            if (d.TryGetValue("Kids", out kids))
            {
                PagesNodes.Add(num);
                Dictionary<string, string> inh2 = new Dictionary<string, string>(inh);
                foreach (string k in InhKeys) { string v; if (d.TryGetValue(k, out v)) inh2[k] = v; }
                foreach (Match km in KidRx.Matches(kids))
                    Walk(int.Parse(km.Groups[1].Value, CultureInfo.InvariantCulture), inh2, res, depth + 1);
            }
            else
            {
                PageRef pr = new PageRef();
                pr.Num = num;
                pr.Inh = inh;
                res.Add(pr);
            }
        }
    }

    static class PdfMerge
    {
        static readonly Encoding L1 = Encoding.GetEncoding(28591);
        static readonly Regex RefRx = new Regex(@"(?<![0-9.])(\d+)\s+(\d+)\s+R(?![A-Za-z0-9])", RegexOptions.Compiled);

        class Item { public int Doc; public int Old; public int New; public bool IsPage; public PageRef Page; }

        public static void Merge(List<string> inputs, string output)
        {
            List<PdfSrc> docs = new List<PdfSrc>();
            List<Item> queue = new List<Item>();
            Dictionary<string, int> map = new Dictionary<string, int>();
            int next = 3; // ۱ = Catalog، ۲ = Pages

            for (int di = 0; di < inputs.Count; di++)
            {
                PdfSrc d = PdfSrc.Load(inputs[di]);
                docs.Add(d);
                foreach (PageRef pr in d.Pages())
                {
                    Item it = new Item();
                    it.Doc = di; it.Old = pr.Num; it.New = next++; it.IsPage = true; it.Page = pr;
                    map[di.ToString(CultureInfo.InvariantCulture) + ":" + pr.Num.ToString(CultureInfo.InvariantCulture)] = it.New;
                    queue.Add(it);
                }
            }
            int pageCount = queue.Count;
            if (pageCount == 0) throw new Exception("صفحه‌ای برای ادغام نبود");
            List<int> pageNums = new List<int>();
            foreach (Item it in queue) pageNums.Add(it.New);

            Dictionary<int, long> offs = new Dictionary<int, long>();
            using (FileStream fs = new FileStream(output, FileMode.Create, FileAccess.Write))
            {
                Write(fs, "%PDF-1.7\n%");
                fs.Write(new byte[] { 0xE2, 0xE3, 0xCF, 0xD3 }, 0, 4);
                Write(fs, "\n");

                int qi = 0;
                while (qi < queue.Count)
                {
                    Item it = queue[qi++];
                    PdfSrc d = docs[it.Doc];
                    offs[it.New] = fs.Position;
                    Write(fs, it.New.ToString(CultureInfo.InvariantCulture) + " 0 obj\n");
                    if (it.IsPage) WritePage(fs, d, it, queue, map, docs);
                    else WriteGeneric(fs, d, it, queue, map);
                    Write(fs, "\nendobj\n");
                }

                // Pages و Catalog
                offs[2] = fs.Position;
                StringBuilder kb = new StringBuilder();
                foreach (int n in pageNums) kb.Append(n.ToString(CultureInfo.InvariantCulture)).Append(" 0 R ");
                Write(fs, "2 0 obj\n<< /Type /Pages /Count " + pageCount + " /Kids [" + kb + "] >>\nendobj\n");
                offs[1] = fs.Position;
                Write(fs, "1 0 obj\n<< /Type /Catalog /Pages 2 0 R >>\nendobj\n");

                long xref = fs.Position;
                int size = 3 + map.Count;
                StringBuilder xb = new StringBuilder();
                xb.Append("xref\n0 ").Append(size).Append("\n0000000000 65535 f \n");
                for (int n = 1; n < size; n++)
                {
                    long o;
                    if (!offs.TryGetValue(n, out o)) { xb.Append("0000000000 00000 f \n"); continue; }
                    xb.Append(o.ToString("0000000000", CultureInfo.InvariantCulture)).Append(" 00000 n \n");
                }
                xb.Append("trailer\n<< /Size ").Append(size).Append(" /Root 1 0 R >>\nstartxref\n").Append(xref).Append("\n%%EOF\n");
                Write(fs, xb.ToString());
            }
        }

        static void Write(Stream s, string t)
        {
            byte[] b = L1.GetBytes(t);
            s.Write(b, 0, b.Length);
        }

        static int NumFor(int doc, int old, PdfSrc d, List<Item> queue, Dictionary<string, int> map)
        {
            if (d.PagesNodes.Contains(old)) return 2;
            string key = doc.ToString(CultureInfo.InvariantCulture) + ":" + old.ToString(CultureInfo.InvariantCulture);
            int n;
            if (map.TryGetValue(key, out n)) return n;
            n = 3 + map.Count; // شمارهٔ بعدی آزاد
            map[key] = n;
            Item it = new Item();
            it.Doc = doc; it.Old = old; it.New = n; it.IsPage = false;
            queue.Add(it);
            return n;
        }

        static string Remap(string text, int doc, PdfSrc d, List<Item> queue, Dictionary<string, int> map)
        {
            return RefRx.Replace(text, delegate (Match m)
            {
                int old = int.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture);
                if (!d.Objs.ContainsKey(old) && !d.PagesNodes.Contains(old)) return "null";
                return NumFor(doc, old, d, queue, map).ToString(CultureInfo.InvariantCulture) + " 0 R";
            });
        }

        static void WritePage(Stream fs, PdfSrc d, Item it, List<Item> queue, Dictionary<string, int> map, List<PdfSrc> docs)
        {
            PdfObj o = d.Objs[it.Old];
            Dictionary<string, string> pd = PdfParse.Dict(o.Body);
            StringBuilder sb = new StringBuilder();
            sb.Append("<< /Type /Page /Parent 2 0 R");
            foreach (KeyValuePair<string, string> kv in pd)
            {
                if (kv.Key == "Parent" || kv.Key == "Type") continue;
                sb.Append(" /").Append(kv.Key).Append(' ').Append(Remap(kv.Value, it.Doc, d, queue, map));
            }
            foreach (KeyValuePair<string, string> kv in it.Page.Inh)
            {
                if (pd.ContainsKey(kv.Key)) continue;
                sb.Append(" /").Append(kv.Key).Append(' ').Append(Remap(kv.Value, it.Doc, d, queue, map));
            }
            sb.Append(" >>");
            Write(fs, sb.ToString());
        }

        static void WriteGeneric(Stream fs, PdfSrc d, Item it, List<Item> queue, Dictionary<string, int> map)
        {
            PdfObj o;
            if (!d.Objs.TryGetValue(it.Old, out o)) { Write(fs, "null"); return; }
            if (!o.IsStream)
            {
                Write(fs, Remap(o.Text, it.Doc, d, queue, map));
                return;
            }
            Dictionary<string, string> sd = PdfParse.Dict(o.Dict);
            StringBuilder sb = new StringBuilder();
            sb.Append("<< /Length ").Append(o.Data.Length);
            foreach (KeyValuePair<string, string> kv in sd)
            {
                if (kv.Key == "Length") continue;
                sb.Append(" /").Append(kv.Key).Append(' ').Append(Remap(kv.Value, it.Doc, d, queue, map));
            }
            sb.Append(" >>\nstream\n");
            Write(fs, sb.ToString());
            fs.Write(o.Data, 0, o.Data.Length);
            Write(fs, "\nendstream");
        }
    }
}
