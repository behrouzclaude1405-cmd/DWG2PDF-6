// DWG2PDF Portable v3
// حالت سریع: accoreconsole + افزونهٔ P2PCore.dll (بدون پنجرهٔ AutoCAD)؛ حالت کامل: اجرای LISP نسخهٔ V10 در AutoCAD.
// سازگار با C# 5 (csc.exe همراه ویندوز) - بدون Visual Studio، بدون NuGet.
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Drawing;
using System.Drawing.Drawing2D;
using System.Globalization;
using System.IO;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;
using System.Windows.Forms;
using Microsoft.Win32;

namespace Dwg2PdfPortable
{
    static class Program
    {
        [STAThread]
        static void Main()
        {
            Application.EnableVisualStyles();
            Application.SetCompatibleTextRenderingDefault(false);
            try { Theme.Apply(Settings.Load().Light); } catch { }
            Application.Run(new MainForm());
        }
    }

    // ================================================================= تم: ویندوز ۱۱، آبی نفتی
    static class Theme
    {
        public static bool Light = false;
        public static Color Accent, AccentHover, AccentDark, AccentSoft, Bg, Card, Input, Border, Text, Muted,
                            Track, DisabledBg, DisabledFg, Good, Header, Idle, IdleText;
        static Color H(string h) { return ColorTranslator.FromHtml(h); }
        static Theme() { Apply(false); }

        public static void Apply(bool light)
        {
            Light = light;
            if (!light)
            {
                Accent = H("#1490D6"); AccentHover = H("#3AA8EC"); AccentDark = H("#0C6CA6"); AccentSoft = H("#10283A");
                Bg = H("#080C11"); Card = H("#10171F"); Input = H("#0A1017"); Border = H("#1F2D3A");
                Text = H("#E8EFF4"); Muted = H("#8DA2B1"); Track = H("#1B2733");
                DisabledBg = H("#141C25"); DisabledFg = H("#566878"); Good = H("#2FBF71");
                Header = H("#0A2438"); Idle = Color.FromArgb(120, 138, 152); IdleText = Color.FromArgb(176, 192, 204);
            }
            else
            {
                Accent = H("#1490D6"); AccentHover = H("#0E7BBB"); AccentDark = H("#0A5F96"); AccentSoft = H("#DCEEFA");
                Bg = H("#EEF2F6"); Card = H("#FFFFFF"); Input = H("#F6F8FA"); Border = H("#CBD5DF");
                Text = H("#14202B"); Muted = H("#506273"); Track = H("#DCE4EB");
                DisabledBg = H("#E6EBF0"); DisabledFg = H("#9AA7B3"); Good = H("#1FA35C");
                Header = H("#1A78B8"); Idle = Color.FromArgb(120, 138, 152); IdleText = Color.FromArgb(70, 86, 100);
            }
        }

        public static Font Ui(float size, FontStyle st) { return new Font("Segoe UI", size, st); }

        public static GraphicsPath Round(Rectangle r, int d)
        {
            GraphicsPath p = new GraphicsPath();
            if (d <= 0) { p.AddRectangle(r); return p; }
            p.AddArc(r.X, r.Y, d, d, 180, 90);
            p.AddArc(r.Right - d, r.Y, d, d, 270, 90);
            p.AddArc(r.Right - d, r.Bottom - d, d, d, 0, 90);
            p.AddArc(r.X, r.Bottom - d, d, d, 90, 90);
            p.CloseFigure();
            return p;
        }
    }

    class RoundButton : Button
    {
        public bool Primary;
        bool hover, down;

        public RoundButton()
        {
            SetStyle(ControlStyles.UserPaint | ControlStyles.AllPaintingInWmPaint |
                     ControlStyles.OptimizedDoubleBuffer | ControlStyles.ResizeRedraw, true);
            FlatStyle = FlatStyle.Flat;
            FlatAppearance.BorderSize = 0;
            Cursor = Cursors.Hand;
            Font = Theme.Ui(9.5f, FontStyle.Regular);
            Height = 36;
            AutoSize = true;
            Margin = new Padding(4);
        }

        public override Size GetPreferredSize(Size proposedSize)
        {
            Size s = TextRenderer.MeasureText(Text, Font);
            return new Size(Math.Max(78, s.Width + 36), 36);
        }

        protected override void OnMouseEnter(EventArgs e) { hover = true; Invalidate(); base.OnMouseEnter(e); }
        protected override void OnMouseLeave(EventArgs e) { hover = false; down = false; Invalidate(); base.OnMouseLeave(e); }
        protected override void OnMouseDown(MouseEventArgs e) { down = true; Invalidate(); base.OnMouseDown(e); }
        protected override void OnMouseUp(MouseEventArgs e) { down = false; Invalidate(); base.OnMouseUp(e); }
        protected override void OnEnabledChanged(EventArgs e) { Invalidate(); base.OnEnabledChanged(e); }

        protected override void OnPaint(PaintEventArgs e)
        {
            Graphics g = e.Graphics;
            g.SmoothingMode = SmoothingMode.AntiAlias;
            g.Clear(Parent != null ? Parent.BackColor : Theme.Card);
            Color bg, fg, bd;
            if (!Enabled) { bg = Theme.DisabledBg; fg = Theme.DisabledFg; bd = Theme.DisabledBg; }
            else if (Primary)
            {
                bg = down ? Theme.AccentDark : (hover ? Theme.AccentHover : Theme.Accent);
                fg = Color.White; bd = bg;
            }
            else
            {
                bg = down ? Theme.Track : (hover ? Theme.AccentSoft : Theme.Input);
                fg = Theme.Text; bd = hover ? Theme.AccentHover : Theme.Border;
            }
            Rectangle r = new Rectangle(0, 0, Width - 1, Height - 1);
            using (GraphicsPath p = Theme.Round(r, 10))
            {
                using (SolidBrush b = new SolidBrush(bg)) g.FillPath(b, p);
                using (Pen pen = new Pen(bd)) g.DrawPath(pen, p);
            }
            TextRenderer.DrawText(g, Text, Font, new Rectangle(0, 0, Width, Height), fg,
                TextFormatFlags.HorizontalCenter | TextFormatFlags.VerticalCenter |
                TextFormatFlags.SingleLine | TextFormatFlags.NoPrefix);
        }
    }

    // کارت سفید با گوشهٔ گرد و عنوان
    class Card : TableLayoutPanel
    {
        public Card(string title, bool fillContent)
        {
            SetStyle(ControlStyles.OptimizedDoubleBuffer | ControlStyles.ResizeRedraw, true);
            BackColor = Theme.Card;
            ColumnCount = 1;
            RowCount = 2;
            Padding = new Padding(16, 12, 16, 14);
            Dock = DockStyle.Fill;
            Margin = new Padding(0, 0, 0, 10);
            AutoSize = !fillContent;
            Label l = new Label();
            l.Text = title;
            l.AutoSize = true;
            l.Font = Theme.Ui(10f, FontStyle.Bold);
            l.ForeColor = Theme.Accent;
            l.Margin = new Padding(0, 0, 0, 8);
            RowStyles.Add(new RowStyle(SizeType.AutoSize));
            RowStyles.Add(fillContent ? new RowStyle(SizeType.Percent, 100) : new RowStyle(SizeType.AutoSize));
            Controls.Add(l, 0, 0);
        }

        public void SetContent(Control c)
        {
            c.Dock = DockStyle.Fill;
            Controls.Add(c, 0, 1);
        }

        protected override void OnPaintBackground(PaintEventArgs e)
        {
            Graphics g = e.Graphics;
            g.SmoothingMode = SmoothingMode.AntiAlias;
            g.Clear(Theme.Bg);
            Rectangle r = new Rectangle(0, 0, Width - 1, Height - 1);
            using (GraphicsPath p = Theme.Round(r, 14))
            {
                using (SolidBrush b = new SolidBrush(Theme.Card)) g.FillPath(b, p);
                using (Pen pen = new Pen(Theme.Border)) g.DrawPath(pen, p);
            }
        }
    }

    // کادر متنی گرد
    class Field : Panel
    {
        public TextBox Box = new TextBox();
        bool focus;

        public Field()
        {
            SetStyle(ControlStyles.OptimizedDoubleBuffer | ControlStyles.ResizeRedraw, true);
            Height = 38;
            MinimumSize = new Size(40, 38);
            Padding = new Padding(10, 9, 10, 5);
            Margin = new Padding(4);
            Dock = DockStyle.Fill;
            Box.BorderStyle = BorderStyle.None;
            Box.Dock = DockStyle.Fill;
            Box.Font = Theme.Ui(9.5f, FontStyle.Regular);
            Box.BackColor = Theme.Input;
            Box.ForeColor = Theme.Text;
            Box.RightToLeft = RightToLeft.No;
            Box.Enter += delegate { focus = true; Invalidate(); };
            Box.Leave += delegate { focus = false; Invalidate(); };
            Controls.Add(Box);
        }

        protected override void OnPaint(PaintEventArgs e)
        {
            Graphics g = e.Graphics;
            g.SmoothingMode = SmoothingMode.AntiAlias;
            g.Clear(Parent != null ? Parent.BackColor : Theme.Card);
            Rectangle r = new Rectangle(0, 0, Width - 1, Height - 1);
            using (GraphicsPath p = Theme.Round(r, 10))
            {
                using (SolidBrush b = new SolidBrush(Theme.Input)) g.FillPath(b, p);
                using (Pen pen = new Pen(focus ? Theme.Accent : Theme.Border, focus ? 2f : 1f)) g.DrawPath(pen, p);
            }
        }
    }

    // نوار پیشرفت باریک و گرد
    class ProgressPill : Control
    {
        int pct;
        public int Pct { get { return pct; } set { pct = Math.Max(0, Math.Min(100, value)); Invalidate(); } }

        public ProgressPill()
        {
            SetStyle(ControlStyles.UserPaint | ControlStyles.AllPaintingInWmPaint |
                     ControlStyles.OptimizedDoubleBuffer | ControlStyles.ResizeRedraw, true);
            Height = 10;
            MinimumSize = new Size(40, 10);
            Dock = DockStyle.Fill;
            Margin = new Padding(4, 10, 4, 10);
        }

        protected override void OnPaint(PaintEventArgs e)
        {
            Graphics g = e.Graphics;
            g.SmoothingMode = SmoothingMode.AntiAlias;
            g.Clear(Parent != null ? Parent.BackColor : Theme.Bg);
            Rectangle r = new Rectangle(0, 0, Width - 1, Height - 1);
            using (GraphicsPath p = Theme.Round(r, Height - 1))
            using (SolidBrush b = new SolidBrush(Theme.Track)) g.FillPath(b, p);
            int w = (int)((Width - 1) * pct / 100.0);
            if (w > Height / 2)
            {
                bool rtl = RightToLeft == RightToLeft.Yes;
                Rectangle f = rtl ? new Rectangle(Width - 1 - w, 0, w, Height - 1) : new Rectangle(0, 0, w, Height - 1);
                using (GraphicsPath p2 = Theme.Round(f, Height - 1))
                using (SolidBrush b2 = new SolidBrush(Theme.Accent)) g.FillPath(b2, p2);
            }
        }
    }

    // ================================================================= پنل مراحل اجرا
    class StepsPanel : Control
    {
        public static readonly string[] Titles = new string[] {
            "آماده‌سازی سیستم", "تحلیل و آماده‌سازی نقشه‌ها", "ساخت PDF", "کاور و ادغام", "پایان و تحویل" };
        public static readonly string[] Descs = new string[] {
            "بررسی AutoCAD، ساخت افزونه و اسکن پوشه‌ها",
            "تشخیص کادرها، ساخت یا بررسی Layout و Zoom Extents",
            "چاپ Layoutها یا Model به‌صورت تک‌رنگ",
            "افزودن صفحه‌های Word/Excel به ابتدای PDF",
            "ذخیرهٔ PDF در پوشه و به‌روزرسانی فایل‌ها" };
        // طیف رنگ هر مرحله: از آبی روشن تا آبی پررنگ
        static readonly Color[] RampL = new Color[] {
            Color.FromArgb(104, 178, 226), Color.FromArgb(58, 150, 214), Color.FromArgb(20, 126, 200),
            Color.FromArgb(12, 102, 176), Color.FromArgb(8, 78, 146) };
        static Color[] Ramp { get { return Theme.Light ? RampL : RampD; } }
        static readonly Color[] RampD = new Color[] {
            Color.FromArgb(143, 211, 250), Color.FromArgb(91, 189, 243), Color.FromArgb(42, 164, 234),
            Color.FromArgb(20, 144, 214), Color.FromArgb(14, 112, 190) };
        static readonly string[] Glyphs = new string[] { "\uE713", "\uE721", "\uE749", "\uE8C8", "\uE7C1" };
        static readonly double[] Weights = new double[] { 5, 35, 35, 10, 15 };
        const int RowH = 66;
        double[] pct = new double[5];
        bool hasGlyphFont;

        public StepsPanel()
        {
            SetStyle(ControlStyles.UserPaint | ControlStyles.AllPaintingInWmPaint |
                     ControlStyles.OptimizedDoubleBuffer | ControlStyles.ResizeRedraw, true);
            Height = 5 * RowH;
            MinimumSize = new Size(200, 5 * RowH);
            Dock = DockStyle.Fill;
            try
            {
                foreach (FontFamily f in FontFamily.Families)
                    if (f.Name == "Segoe MDL2 Assets") { hasGlyphFont = true; break; }
            }
            catch (Exception) { }
        }

        public void Reset() { for (int i = 0; i < pct.Length; i++) pct[i] = 0; Invalidate(); }
        public void Set(int i, double p)
        {
            if (i < 0 || i >= pct.Length) return;
            p = Math.Max(0, Math.Min(100, p));
            if (p > pct[i]) { pct[i] = p; Invalidate(); }
        }
        public void FinishAll() { for (int i = 0; i < pct.Length; i++) pct[i] = 100; Invalidate(); }
        public double Overall()
        {
            double t = 0, w = 0;
            for (int i = 0; i < pct.Length; i++) { t += Weights[i] * pct[i]; w += Weights[i]; }
            return t / w;
        }

        static string Fa(string t)
        {
            StringBuilder sb = new StringBuilder();
            foreach (char c in t) sb.Append(c >= '0' && c <= '9' ? (char)(0x06F0 + (c - '0')) : c);
            return sb.ToString();
        }

        static Color Mix(Color a, Color b, double t)
        {
            return Color.FromArgb((int)(a.R + (b.R - a.R) * t), (int)(a.G + (b.G - a.G) * t), (int)(a.B + (b.B - a.B) * t));
        }

        protected override void OnPaint(PaintEventArgs e)
        {
            Graphics g = e.Graphics;
            g.SmoothingMode = SmoothingMode.AntiAlias;
            g.TextRenderingHint = System.Drawing.Text.TextRenderingHint.ClearTypeGridFit;
            g.Clear(Theme.Card);
            int active = -1;
            for (int i = 0; i < pct.Length; i++) { if (pct[i] < 100) { active = i; break; } }
            int rowH = Math.Max(RowH, Height / pct.Length);
            using (StringFormat sf = new StringFormat())
            using (Font ft = Theme.Ui(13.5f, FontStyle.Bold))
            using (Font fd = Theme.Ui(10.5f, FontStyle.Bold))
            using (Font fp = Theme.Ui(11.5f, FontStyle.Bold))
            using (Font fg = new Font(hasGlyphFont ? "Segoe MDL2 Assets" : "Segoe UI", 17f, FontStyle.Regular))
            {
                sf.FormatFlags = StringFormatFlags.DirectionRightToLeft | StringFormatFlags.NoWrap;
                sf.Alignment = StringAlignment.Near;
                sf.Trimming = StringTrimming.EllipsisCharacter;
                for (int i = 0; i < pct.Length; i++)
                {
                    int y = i * rowH;
                    bool done = pct[i] >= 100, act = i == active;
                    Color sc = Ramp[i];
                    Color main = (done || act || pct[i] > 0) ? sc : Theme.Idle;
                    Rectangle rr = new Rectangle(3, y + 3, Width - 7, rowH - 6);
                    if (act)
                    {
                        using (GraphicsPath gp = Theme.Round(rr, 14))
                        {
                            using (SolidBrush b = new SolidBrush(Mix(Theme.Card, sc, 0.14))) g.FillPath(b, gp);
                            using (Pen pn = new Pen(Mix(Theme.Card, sc, 0.55), 1.5f)) g.DrawPath(pn, gp);
                        }
                    }
                    // دایرهٔ آیکون (سمت راست)
                    int d = 48;
                    int cx = Width - 18 - d / 2, cy = y + rowH / 2;
                    Rectangle ic = new Rectangle(cx - d / 2, cy - d / 2, d, d);
                    using (SolidBrush b = new SolidBrush(Mix(Theme.Card, main, 0.10))) g.FillEllipse(b, ic);
                    using (Pen pn = new Pen(main, 2f)) g.DrawEllipse(pn, ic);
                    string gl = hasGlyphFont ? Glyphs[i] : Fa((i + 1).ToString(CultureInfo.InvariantCulture));
                    TextRenderer.DrawText(g, gl, fg, ic, main,
                        TextFormatFlags.HorizontalCenter | TextFormatFlags.VerticalCenter | TextFormatFlags.NoPadding);
                    if (done)
                    {
                        Rectangle bd = new Rectangle(ic.Right - 15, ic.Bottom - 15, 17, 17);
                        using (SolidBrush b = new SolidBrush(Theme.Good)) g.FillEllipse(b, bd);
                        using (Pen pn = new Pen(Theme.Card, 1.6f)) g.DrawEllipse(pn, bd);
                        using (Pen pn = new Pen(Color.White, 2f))
                        {
                            pn.StartCap = LineCap.Round; pn.EndCap = LineCap.Round; pn.LineJoin = LineJoin.Round;
                            g.DrawLines(pn, new Point[] { new Point(bd.Left + 4, bd.Top + 9), new Point(bd.Left + 7, bd.Top + 12), new Point(bd.Left + 13, bd.Top + 5) });
                        }
                    }
                    int x2 = ic.Left - 14, x1 = 16;
                    Color tcol = (act || done || pct[i] > 0) ? Theme.Text : Theme.IdleText;
                    RectangleF tr = new RectangleF(x1, y + 5, x2 - x1, 25);
                    using (SolidBrush b = new SolidBrush(tcol)) g.DrawString(Titles[i], ft, b, tr, sf);
                    RectangleF dr = new RectangleF(x1, y + 27, x2 - x1, 19);
                    using (SolidBrush b = new SolidBrush(Mix(Theme.Muted, sc, 0.25))) g.DrawString(Descs[i], fd, b, dr, sf);
                    // نوار پیشرفت (از راست پر می‌شود) و درصد در سمت چپ
                    int bx1 = x1 + 58, bw = x2 - bx1, by = y + rowH - 15;
                    if (bw > 10)
                    {
                        Rectangle tk = new Rectangle(bx1, by, bw, 8);
                        using (GraphicsPath gp = Theme.Round(tk, 8))
                        using (SolidBrush b = new SolidBrush(Theme.Track)) g.FillPath(b, gp);
                        int fw = (int)(bw * pct[i] / 100.0);
                        if (fw > 8)
                        {
                            Rectangle fr = new Rectangle(bx1 + bw - fw, by, fw, 8);
                            using (GraphicsPath gp = Theme.Round(fr, 8))
                            using (SolidBrush b = new SolidBrush(sc)) g.FillPath(b, gp);
                        }
                    }
                    TextRenderer.DrawText(g, Fa(((int)Math.Round(pct[i])).ToString(CultureInfo.InvariantCulture)) + "٪", fp,
                        new Rectangle(x1, by - 8, 56, 24), done || act || pct[i] > 0 ? sc : Theme.Muted,
                        TextFormatFlags.Left | TextFormatFlags.VerticalCenter | TextFormatFlags.NoPadding);
                }
            }
        }
    }

    // ================================================================= تنظیمات (کنار برنامه، پوشهٔ Data)
    class Settings
    {
        public string AcadExe = "";
        public string RootDir = "";
        public string Paper = "A3";      // A4 A3 A2 A1 A0 یا AUTO
        public bool KeepLayouts = true;
        public bool KeepRunFiles = false;
        public string ExtraArgs = "";
        public string Mode = "FAST";      // FAST = بدون پنجره، FULL = AutoCAD کامل
        public int Parallel = 3;
        public bool Purge = true;          // Purge All پیش از ذخیره (settings.ini: Purge=0 برای خاموش کردن)
        public bool Light = false;         // Theme=light برای تم روشن
        public bool ZoomExt = true;        // Zoom Extents در Layoutها (ZoomExt=0 برای خاموش کردن)           // تعداد پردازش همزمان در آماده‌سازی فایل‌های پوشهٔ چندفایلی

        public static string DataDir;

        static Settings()
        {
            string d = Path.Combine(AppDomain.CurrentDomain.BaseDirectory, "Data");
            try
            {
                Directory.CreateDirectory(d);
                string probe = Path.Combine(d, ".w");
                File.WriteAllText(probe, "1");
                File.Delete(probe);
            }
            catch
            {
                d = Path.Combine(Path.GetTempPath(), "DWG2PDF-Data");
                Directory.CreateDirectory(d);
            }
            DataDir = d;
        }

        public static string IniPath { get { return Path.Combine(DataDir, "settings.ini"); } }
        public static string LogDir { get { return Path.Combine(DataDir, "logs"); } }

        // مسیر کار موقت فقط ASCII (AutoCAD با مسیر فارسی در LISP مشکل پیدا می‌کند)
        public static string TempBase()
        {
            string t = Path.Combine(Path.GetTempPath(), "DWG2PDF");
            bool ascii = true;
            foreach (char c in t) { if (c > 127) { ascii = false; break; } }
            if (ascii) return t;
            return Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.CommonApplicationData), "DWG2PDF-Temp");
        }

        public static Settings Load()
        {
            Settings s = new Settings();
            try
            {
                if (File.Exists(IniPath))
                {
                    foreach (string line in File.ReadAllLines(IniPath, Encoding.UTF8))
                    {
                        int i = line.IndexOf('=');
                        if (i <= 0) continue;
                        string k = line.Substring(0, i).Trim();
                        string v = line.Substring(i + 1).Trim();
                        switch (k)
                        {
                            case "AcadExe": s.AcadExe = v; break;
                            case "RootDir": s.RootDir = v; break;
                            case "Paper": s.Paper = v; break;
                            case "KeepLayouts": s.KeepLayouts = v == "1"; break;
                            case "KeepRunFiles": s.KeepRunFiles = v == "1"; break;
                            case "ExtraArgs": s.ExtraArgs = v; break;
                            case "Mode": s.Mode = (v == "FULL") ? "FULL" : "FAST"; break;
                            case "Purge": s.Purge = v != "0"; break;
                            case "Theme": s.Light = v.ToLowerInvariant() == "light"; break;
                            case "ZoomExt": s.ZoomExt = v != "0"; break;
                            case "Parallel":
                                {
                                    int pv;
                                    if (int.TryParse(v, out pv) && pv >= 1 && pv <= 8) s.Parallel = pv;
                                    break;
                                }
                        }
                    }
                }
            }
            catch { }
            return s;
        }

        public void Save()
        {
            try
            {
                string[] l = new string[] {
                    "AcadExe=" + AcadExe, "RootDir=" + RootDir, "Paper=" + Paper,
                    "KeepLayouts=" + (KeepLayouts ? "1" : "0"),
                    "KeepRunFiles=" + (KeepRunFiles ? "1" : "0"),
                    "ExtraArgs=" + ExtraArgs, "Mode=" + Mode, "Parallel=" + Parallel,
                    "Theme=" + (Light ? "light" : "dark"), "Purge=" + (Purge ? "1" : "0"), "ZoomExt=" + (ZoomExt ? "1" : "0") };
                File.WriteAllLines(IniPath, l, new UTF8Encoding(false));
            }
            catch { }
        }
    }

    // ================================================================= پیدا کردن AutoCAD (acad.exe)
    static class AcadFinder
    {
        public static string Find()
        {
            List<string> found = new List<string>();
            try
            {
                RegistryView[] views = new RegistryView[] { RegistryView.Registry64, RegistryView.Registry32 };
                foreach (RegistryView v in views)
                {
                    using (RegistryKey b = RegistryKey.OpenBaseKey(RegistryHive.LocalMachine, v))
                    using (RegistryKey k = b.OpenSubKey(@"SOFTWARE\Autodesk\AutoCAD"))
                    {
                        if (k == null) continue;
                        foreach (string rel in k.GetSubKeyNames())
                        {
                            using (RegistryKey rk = k.OpenSubKey(rel))
                            {
                                if (rk == null) continue;
                                foreach (string acad in rk.GetSubKeyNames())
                                {
                                    using (RegistryKey ak = rk.OpenSubKey(acad))
                                    {
                                        if (ak == null) continue;
                                        object loc = ak.GetValue("AcadLocation");
                                        if (loc == null) continue;
                                        string p = Path.Combine(loc.ToString(), "acad.exe");
                                        if (File.Exists(p) && !found.Contains(p)) found.Add(p);
                                    }
                                }
                            }
                        }
                    }
                }
            }
            catch { }
            try
            {
                string[] roots = new string[] {
                    Environment.GetEnvironmentVariable("ProgramFiles"),
                    Environment.GetEnvironmentVariable("ProgramW6432") };
                foreach (string pf in roots)
                {
                    if (string.IsNullOrEmpty(pf)) continue;
                    string ad = Path.Combine(pf, "Autodesk");
                    if (!Directory.Exists(ad)) continue;
                    foreach (string d in Directory.GetDirectories(ad, "AutoCAD*"))
                    {
                        string p = Path.Combine(d, "acad.exe");
                        if (File.Exists(p) && !found.Contains(p)) found.Add(p);
                    }
                }
            }
            catch { }
            if (found.Count == 0) return "";
            found.Sort(StringComparer.OrdinalIgnoreCase);
            return found[found.Count - 1];
        }
    }

    // ================================================================= کار هر پوشه
    class Job
    {
        public string Folder;
        public int Count;
        public string Expected;   // PDF مورد انتظار (نام نهایی)
        public string LispPdf;    // نامی که LISP در حالت کامل می‌سازد (نام پوشه)
        public string Base;       // نام پایه برای حالت تک‌فایل
        public string[] Dwgs;     // فایل‌های DWG همین پوشه
        public string[] Covers;   // فایل‌های Word/Excel کنار DWG (کاور)

        public bool IsDone(DateTime since)
        {
            try
            {
                if (File.Exists(Expected) && File.GetLastWriteTime(Expected) >= since) return true;
                if (LispPdf != null && File.Exists(LispPdf) && File.GetLastWriteTime(LispPdf) >= since) return true;
                if (Count == 1)
                {
                    foreach (string f in Directory.GetFiles(Folder, Base + "_page*.pdf"))
                        if (File.GetLastWriteTime(f) >= since) return true;
                }
            }
            catch { }
            return false;
        }
    }

    // ================================================================= پنجرهٔ اصلی
    class MainForm : Form
    {
        [DllImport("dwmapi.dll")]
        static extern int DwmSetWindowAttribute(IntPtr hwnd, int attr, ref int val, int size);

        Settings S = Settings.Load();
        Field fRoot, fAcad, fExtra;
        ListBox lst;
        ComboBox cmbPaper;
        CheckBox chkKeep;
        ProgressPill bar;
        Label lblStatus, lblTime;
        StepsPanel steps;
        System.Windows.Forms.Timer tick;
        DateTime tStart;
        TextBox txtLog;
        RoundButton btnStart, btnCancel;
        List<Job> jobs = new List<Job>();
        Thread worker;
        volatile bool cancel;
        Process acadProc;
        FastEngine fast;
        ComboBox cmbMode;
        readonly object logLock = new object();
        string logFile;

        public MainForm()
        {
            Text = "تبدیل DWG به PDF";
            Font = Theme.Ui(9.5f, FontStyle.Regular);
            BackColor = Theme.Bg;
            ForeColor = Theme.Text;
            RightToLeft = RightToLeft.Yes;
            RightToLeftLayout = true;
            int hh = Math.Min(1040, Screen.PrimaryScreen.WorkingArea.Height - 20);
            Size = new Size(1000, hh);
            MinimumSize = new Size(860, Math.Min(900, hh));
            StartPosition = FormStartPosition.CenterScreen;
            try { Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { }
            DoubleBuffered = true;

            TableLayoutPanel root = new TableLayoutPanel();
            root.Dock = DockStyle.Fill;
            root.ColumnCount = 1;
            root.RowCount = 6;
            root.Padding = new Padding(16, 12, 16, 8);
            root.RowStyles.Add(new RowStyle(SizeType.AutoSize));          // پوشهٔ اصلی
            root.RowStyles.Add(new RowStyle(SizeType.Percent, 50));       // فهرست پوشه‌ها
            root.RowStyles.Add(new RowStyle(SizeType.AutoSize));          // تنظیمات
            root.RowStyles.Add(new RowStyle(SizeType.AutoSize));          // مراحل اجرا
            root.RowStyles.Add(new RowStyle(SizeType.AutoSize));          // پیشرفت کلی
            root.RowStyles.Add(new RowStyle(SizeType.Percent, 50));       // گزارش
            Panel scroll = new Panel();
            scroll.Dock = DockStyle.Fill;
            scroll.AutoScroll = true;
            scroll.AutoScrollMinSize = new Size(820, 960);   // اگر پنجره کوتاه بود، اسکرول می‌آید و هیچ بخشی بریده نمی‌شود
            scroll.BackColor = Theme.Bg;
            scroll.Controls.Add(root);
            Controls.Add(scroll);

            // --- هدر
            Panel header = new Panel();
            header.Dock = DockStyle.Top;
            header.Height = 56;
            header.BackColor = Theme.Header;
            Label t1 = new Label();
            t1.Text = "تبدیل دسته‌ای DWG به PDF";
            t1.Font = Theme.Ui(16f, FontStyle.Bold);
            t1.ForeColor = Color.White;
            t1.AutoSize = true;
            t1.Location = new Point(0, 0);
            TableLayoutPanel ht = new TableLayoutPanel();
            ht.Dock = DockStyle.Fill;
            ht.ColumnCount = 1;
            ht.RowCount = 1;
            ht.Padding = new Padding(22, 10, 22, 6);
            ht.BackColor = Theme.Header;
            ht.Controls.Add(t1, 0, 0);
            header.Controls.Add(ht);
            Controls.Add(header);

            // --- پوشهٔ اصلی
            Card c1 = new Card("پوشهٔ اصلی نقشه‌ها", false);
            fRoot = new Field();
            RoundButton bRoot = new RoundButton(); bRoot.Text = "انتخاب پوشه...";
            bRoot.Click += delegate { BrowseRoot(); };
            fRoot.Box.Leave += delegate { Rescan(); };
            fRoot.Box.KeyDown += delegate (object s, KeyEventArgs e) { if (e.KeyCode == Keys.Enter) Rescan(); };
            c1.SetContent(MakeRow(fRoot, bRoot));
            root.Controls.Add(c1, 0, 0);

            // --- فهرست پوشه‌ها
            Card c2 = new Card("پوشه‌های پیدا‌شده و PDF مورد انتظار", true);
            lst = new ListBox();
            lst.BorderStyle = BorderStyle.None;
            lst.BackColor = Theme.Input;
            lst.ForeColor = Theme.Text;
            lst.RightToLeft = RightToLeft.No;
            lst.HorizontalScrollbar = true;
            lst.IntegralHeight = false;
            lst.Font = Theme.Ui(9f, FontStyle.Regular);
            c2.SetContent(lst);
            c2.MinimumSize = new Size(0, 96);
            root.Controls.Add(c2, 0, 1);

            // --- تنظیمات
            Card c3 = new Card("تنظیمات", false);
            TableLayoutPanel st = new TableLayoutPanel();
            st.AutoSize = true;
            st.ColumnCount = 1;
            st.RowCount = 3;
            st.BackColor = Theme.Card;
            fAcad = new Field();
            RoundButton bAcad = new RoundButton(); bAcad.Text = "انتخاب...";
            RoundButton bFind = new RoundButton(); bFind.Text = "تشخیص خودکار";
            bAcad.Click += delegate
            {
                using (OpenFileDialog d = new OpenFileDialog())
                {
                    d.Filter = "acad.exe|acad.exe|همهٔ فایل‌ها|*.*";
                    if (d.ShowDialog() == DialogResult.OK) fAcad.Box.Text = d.FileName;
                }
            };
            bFind.Click += delegate
            {
                string p = AcadFinder.Find();
                if (p.Length == 0) MessageBox.Show("AutoCAD (acad.exe) پیدا نشد. مسیر را دستی انتخاب کنید.", Text);
                else fAcad.Box.Text = p;
            };
            Label la = MakeLabel("مسیر AutoCAD (acad.exe) — برای حالت سریع، accoreconsole.exe از همان پوشه استفاده می‌شود:");
            st.Controls.Add(la, 0, 0);
            st.Controls.Add(MakeRow(fAcad, bAcad, bFind), 0, 1);

            FlowLayoutPanel opts = new FlowLayoutPanel();
            opts.AutoSize = true;
            opts.BackColor = Theme.Card;
            opts.WrapContents = true;
            Label lp = MakeLabel("اندازهٔ کاغذ:");
            lp.Margin = new Padding(4, 10, 4, 4);
            cmbPaper = new ComboBox();
            cmbPaper.DropDownStyle = ComboBoxStyle.DropDownList;
            cmbPaper.FlatStyle = FlatStyle.Flat;
            cmbPaper.BackColor = Theme.Input; cmbPaper.ForeColor = Theme.Text;
            cmbPaper.Font = Theme.Ui(9.5f, FontStyle.Regular);
            cmbPaper.Width = 190;
            cmbPaper.Margin = new Padding(4, 6, 14, 4);
            cmbPaper.RightToLeft = RightToLeft.No;
            cmbPaper.Items.AddRange(new object[] { "A3", "A4", "A2", "A1", "A0", "متناسب با اندازهٔ صفحه" });
            chkKeep = new CheckBox(); chkKeep.Text = "Layoutهای ساخته‌شده در فایل بمانند"; chkKeep.AutoSize = true; chkKeep.Margin = new Padding(8, 10, 8, 4);
            chkKeep.BackColor = Theme.Card; chkKeep.ForeColor = Theme.Text;
            Label lm = MakeLabel("روش اجرا:");
            lm.Margin = new Padding(4, 10, 4, 4);
            cmbMode = new ComboBox();
            cmbMode.DropDownStyle = ComboBoxStyle.DropDownList;
            cmbMode.FlatStyle = FlatStyle.Flat;
            cmbMode.BackColor = Theme.Input; cmbMode.ForeColor = Theme.Text;
            cmbMode.Font = Theme.Ui(9.5f, FontStyle.Regular);
            cmbMode.Width = 290;
            cmbMode.Margin = new Padding(4, 6, 14, 4);
            cmbMode.RightToLeft = RightToLeft.No;
            cmbMode.Items.AddRange(new object[] { "سریع — بدون پنجرهٔ AutoCAD (Core Console)", "AutoCAD کامل — اجرای LISP شما (کندتر)" });
            opts.Controls.AddRange(new Control[] { lm, cmbMode, lp, cmbPaper, chkKeep });
            st.Controls.Add(opts, 0, 2);
            c3.SetContent(st);
            root.Controls.Add(c3, 0, 2);

            // --- پیشرفت
            TableLayoutPanel pr = new TableLayoutPanel();
            pr.Dock = DockStyle.Fill;
            pr.AutoSize = true;
            pr.ColumnCount = 3;
            pr.RowCount = 1;
            pr.ColumnStyles.Add(new ColumnStyle(SizeType.Percent, 100));
            pr.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
            pr.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
            bar = new ProgressPill();
            lblStatus = new Label();
            lblStatus.AutoSize = true;
            lblStatus.ForeColor = Theme.Muted;
            lblStatus.Anchor = AnchorStyles.None;
            lblStatus.Text = "آماده";
            pr.Controls.Add(bar, 0, 0);
            pr.Controls.Add(lblStatus, 1, 0);
            lblTime = new Label();
            lblTime.AutoSize = true;
            lblTime.ForeColor = Theme.Text;
            lblTime.Anchor = AnchorStyles.None;
            lblTime.Margin = new Padding(14, 3, 4, 3);
            lblTime.Text = "";
            pr.Controls.Add(lblTime, 2, 0);
            root.Controls.Add(pr, 0, 4);

            // --- مراحل اجرا
            Card cs = new Card("مراحل اجرا", false);
            steps = new StepsPanel();
            cs.SetContent(steps);
            root.Controls.Add(cs, 0, 3);
            tick = new System.Windows.Forms.Timer();
            tick.Interval = 500;
            tick.Tick += delegate { UpdateTimes(); };

            // --- گزارش
            Card c5 = new Card("گزارش", true);
            txtLog = new TextBox();
            txtLog.Multiline = true;
            txtLog.ReadOnly = true;
            txtLog.ScrollBars = ScrollBars.Vertical;
            txtLog.BorderStyle = BorderStyle.None;
            txtLog.BackColor = Theme.Input;
            txtLog.ForeColor = Theme.Text;
            txtLog.RightToLeft = RightToLeft.No;
            txtLog.Font = new Font("Consolas", 9f);
            c5.SetContent(txtLog);
            c5.MinimumSize = new Size(0, 120);
            root.Controls.Add(c5, 0, 5);

            // --- دکمه‌ها
            FlowLayoutPanel bt = new FlowLayoutPanel();
            bt.AutoSize = true;
            bt.Dock = DockStyle.Fill;
            btnStart = new RoundButton(); btnStart.Text = "شروع تبدیل"; btnStart.Primary = true;
            btnCancel = new RoundButton(); btnCancel.Text = "لغو"; btnCancel.Enabled = false;
            RoundButton bRescan = new RoundButton(); bRescan.Text = "اسکن دوبارهٔ پوشه";
            RoundButton bOpen = new RoundButton(); bOpen.Text = "باز کردن پوشه";
            RoundButton bLogs = new RoundButton(); bLogs.Text = "پوشهٔ گزارش‌ها";
            RoundButton bTheme = new RoundButton(); bTheme.Text = Theme.Light ? "تم تیره" : "تم روشن";
            bTheme.Click += delegate
            {
                if (worker != null && worker.IsAlive) { MessageBox.Show("بعد از پایان اجرا می‌توانید تم را عوض کنید.", Text); return; }
                ReadUi(); S.Light = !Theme.Light; S.Save();
                Application.Restart();
            };
            btnStart.Click += delegate { OnStart(); };
            btnCancel.Click += delegate { cancel = true; KillAcad(); };
            bRescan.Click += delegate { Rescan(); };
            bOpen.Click += delegate
            {
                string r = fRoot.Box.Text.Trim();
                if (Directory.Exists(r)) Process.Start("explorer.exe", "\"" + r + "\"");
            };
            bLogs.Click += delegate { Directory.CreateDirectory(Settings.LogDir); Process.Start("explorer.exe", "\"" + Settings.LogDir + "\""); };
            bt.Controls.AddRange(new Control[] { btnStart, btnCancel, bRescan, bOpen, bLogs, bTheme });
            bt.Dock = DockStyle.Fill;
            TableLayoutPanel bottom = new TableLayoutPanel();
            bottom.Dock = DockStyle.Fill;
            bottom.AutoSize = true;
            bottom.ColumnCount = 2;
            bottom.RowCount = 1;
            bottom.ColumnStyles.Add(new ColumnStyle(SizeType.Percent, 100));
            bottom.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
            bottom.Controls.Add(bt, 0, 0);
            try
            {
                using (Stream ls = System.Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("logo.png"))
                {
                    if (ls != null)
                    {
                        Image logo = Image.FromStream(ls);
                        PictureBox pb = new PictureBox();
                        pb.Image = logo;
                        pb.SizeMode = PictureBoxSizeMode.Zoom;
                        pb.Size = new Size(250, 106);
                        pb.BackColor = Color.Transparent;
                        pb.Margin = new Padding(4, 2, 4, 2);
                        bottom.Controls.Add(pb, 1, 0);
                    }
                }
            }
            catch { }
            // دکمه‌ها و لوگو: همیشه چسبیده به پایین پنجره (جدا از جدول وسط)
            Panel bottomHost = new Panel();
            bottomHost.Dock = DockStyle.Bottom;
            bottomHost.Height = 122;
            bottomHost.Padding = new Padding(16, 4, 16, 8);
            bottomHost.BackColor = Theme.Bg;
            bottom.Dock = DockStyle.Fill;
            bottomHost.Controls.Add(bottom);
            Controls.Add(bottomHost);

            // کشیدن و رها کردن پوشه (یا یک فایل DWG) روی پنجره
            AllowDrop = true;
            DragEnter += OnDragEnterPath;
            DragDrop += OnDropPath;
            foreach (Control dc in new Control[] { root, fRoot, fRoot.Box, lst, c1, c2 })
            {
                dc.AllowDrop = true;
                dc.DragEnter += OnDragEnterPath;
                dc.DragDrop += OnDropPath;
            }

            // مقداردهی از تنظیمات
            fRoot.Box.Text = S.RootDir;
            fAcad.Box.Text = S.AcadExe;
            if (fAcad.Box.Text.Length == 0 || !File.Exists(fAcad.Box.Text)) fAcad.Box.Text = AcadFinder.Find();
            int pi = cmbPaper.Items.IndexOf(S.Paper);
            cmbPaper.SelectedIndex = S.Paper == "AUTO" ? 5 : (pi >= 0 ? pi : 0);
            cmbMode.SelectedIndex = S.Mode == "FULL" ? 1 : 0;
            chkKeep.Checked = S.KeepLayouts;
            Rescan();

            FormClosing += delegate (object s, FormClosingEventArgs e)
            {
                if (worker != null && worker.IsAlive)
                {
                    if (MessageBox.Show("اجرا در جریان است. خارج شوید و AutoCAD بسته شود؟", Text, MessageBoxButtons.YesNo) != DialogResult.Yes)
                    { e.Cancel = true; return; }
                    cancel = true;
                    KillAcad();
                }
                ReadUi();
                S.Save();
            };
        }

        // نوار عنوان ویندوز ۱۱ هم آبی نفتی شود (در نسخه‌های قدیمی‌تر بی‌اثر است)
        protected override void OnHandleCreated(EventArgs e)
        {
            base.OnHandleCreated(e);
            try
            {
                int cap = Theme.Bg.R | (Theme.Bg.G << 8) | (Theme.Bg.B << 16);
                int txt = Theme.Light ? 0x00000000 : 0x00FFFFFF;
                int round = 2;
                int dark = Theme.Light ? 0 : 1;
                DwmSetWindowAttribute(Handle, 20, ref dark, 4);
                DwmSetWindowAttribute(Handle, 35, ref cap, 4);
                DwmSetWindowAttribute(Handle, 36, ref txt, 4);
                DwmSetWindowAttribute(Handle, 33, ref round, 4);
            }
            catch { }
        }

        static string Fmt(TimeSpan t)
        {
            return ((int)t.TotalHours).ToString("00", CultureInfo.InvariantCulture) + ":" +
                   t.Minutes.ToString("00", CultureInfo.InvariantCulture) + ":" +
                   t.Seconds.ToString("00", CultureInfo.InvariantCulture);
        }

        void UpdateTimes()
        {
            double ov = steps.Overall();
            bar.Pct = (int)ov;
            TimeSpan el = DateTime.Now - tStart;
            string rem = "—";
            if (ov >= 100) rem = "00:00:00";
            else if (ov >= 3 && el.TotalSeconds >= 3)
                rem = "~" + Fmt(TimeSpan.FromSeconds(el.TotalSeconds * (100.0 - ov) / ov));
            lblTime.Text = "زمان اجرا: " + Fmt(el) + "    باقی‌مانده: " + rem + "    " + ((int)ov) + "٪";
        }

        void StepSet(int stage, double pct)
        {
            Ui(delegate { steps.Set(stage, pct); });
        }

        Label MakeLabel(string text)
        {
            Label l = new Label();
            l.Text = text;
            l.AutoSize = true;
            l.ForeColor = Theme.Muted;
            l.Margin = new Padding(4, 4, 4, 0);
            return l;
        }

        TableLayoutPanel MakeRow(Field f, params RoundButton[] btns)
        {
            TableLayoutPanel t = new TableLayoutPanel();
            t.Dock = DockStyle.Fill;
            t.AutoSize = true;
            t.BackColor = Theme.Card;
            t.ColumnCount = 1 + btns.Length;
            t.RowCount = 1;
            t.ColumnStyles.Add(new ColumnStyle(SizeType.Percent, 100));
            for (int i = 0; i < btns.Length; i++) t.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
            t.Controls.Add(f, 0, 0);
            for (int i = 0; i < btns.Length; i++) { btns[i].Anchor = AnchorStyles.None; t.Controls.Add(btns[i], 1 + i, 0); }
            return t;
        }

        void ReadUi()
        {
            S.RootDir = fRoot.Box.Text.Trim();
            S.AcadExe = fAcad.Box.Text.Trim();
            S.Paper = cmbPaper.SelectedIndex == 5 ? "AUTO" : (string)cmbPaper.SelectedItem;
            S.Mode = cmbMode.SelectedIndex == 1 ? "FULL" : "FAST";
            S.KeepLayouts = chkKeep.Checked;
        }

        void OnDragEnterPath(object sender, DragEventArgs e)
        {
            e.Effect = e.Data.GetDataPresent(DataFormats.FileDrop) ? DragDropEffects.Copy : DragDropEffects.None;
        }

        void OnDropPath(object sender, DragEventArgs e)
        {
            try
            {
                string[] items = e.Data.GetData(DataFormats.FileDrop) as string[];
                if (items == null || items.Length == 0) return;
                string p = items[0];
                if (File.Exists(p)) p = Path.GetDirectoryName(p);
                if (Directory.Exists(p)) { fRoot.Box.Text = p; Rescan(); }
            }
            catch { }
        }

        void BrowseRoot()
        {
            using (FolderBrowserDialog d = new FolderBrowserDialog())
            {
                d.Description = "پوشهٔ اصلی که نقشه‌ها (و زیرپوشه‌ها) در آن است";
                if (Directory.Exists(fRoot.Box.Text)) d.SelectedPath = fRoot.Box.Text;
                if (d.ShowDialog() == DialogResult.OK) { fRoot.Box.Text = d.SelectedPath; Rescan(); }
            }
        }

        // ---------------------------------------------------------- اسکن پوشه‌ها
        void Scan(string dir, List<Job> outList)
        {
            string[] dwgs;
            try { dwgs = Directory.GetFiles(dir, "*.dwg", SearchOption.TopDirectoryOnly); }
            catch { return; }
            if (dwgs.Length > 0)
            {
                Job j = new Job();
                j.Folder = dir;
                j.Count = dwgs.Length;
                j.Dwgs = dwgs;
                j.Covers = CoverBuilder.Find(dir);
                if (dwgs.Length == 1)
                {
                    j.Base = Path.GetFileNameWithoutExtension(dwgs[0]);
                    j.Expected = Path.Combine(dir, j.Base + ".pdf");
                }
                else
                {
                    j.Base = Path.GetFileName(dir.TrimEnd('\\', '/'));
                    j.Base = Path.GetFileNameWithoutExtension(j.Base);
                    j.Expected = Path.Combine(dir, j.Base + ".pdf");
                    j.LispPdf = j.Expected;
                    // اگر در پوشه فایلی با پسوند aepx هست، PDF ترکیبی به نام همان فایل ذخیره می‌شود
                    try
                    {
                        string[] ae = Directory.GetFiles(dir, "*.aepx", SearchOption.TopDirectoryOnly);
                        if (ae.Length > 0)
                        {
                            Array.Sort(ae, StringComparer.OrdinalIgnoreCase);
                            j.Base = Path.GetFileNameWithoutExtension(ae[0]);
                            j.Expected = Path.Combine(dir, j.Base + ".pdf");
                        }
                    }
                    catch { }
                }
                outList.Add(j);
            }
            try
            {
                foreach (string sub in Directory.GetDirectories(dir)) Scan(sub, outList);
            }
            catch { }
        }

        void Rescan()
        {
            jobs.Clear();
            lst.Items.Clear();
            string r = fRoot.Box.Text.Trim();
            if (r.Length == 0 || !Directory.Exists(r))
            {
                lblStatus.Text = "پوشه انتخاب نشده";
                return;
            }
            Scan(r, jobs);
            foreach (Job j in jobs)
            {
                string kind = j.Count == 1 ? "۱ فایل: تشخیص کادرها و PDF چندصفحه‌ای" : (j.Count + " فایل: یک PDF ترکیبی");
                if (j.Covers != null && j.Covers.Length > 0) kind += " + کاور (" + j.Covers.Length + " فایل Word/Excel)";
                lst.Items.Add(j.Folder + "   [" + kind + "]  ->  " + Path.GetFileName(j.Expected));
            }
            lblStatus.Text = jobs.Count + " پوشه";
        }

        // ---------------------------------------------------------- گزارش
        void Ui(Action a)
        {
            if (IsDisposed || !IsHandleCreated) return;
            try { BeginInvoke((MethodInvoker)delegate { a(); }); } catch { }
        }

        void AppendLog(string msg)
        {
            string line = DateTime.Now.ToString("HH:mm:ss") + "  " + msg;
            lock (logLock)
            {
                try
                {
                    if (logFile == null)
                    {
                        Directory.CreateDirectory(Settings.LogDir);
                        logFile = Path.Combine(Settings.LogDir, DateTime.Now.ToString("yyyyMMdd-HHmmss") + ".txt");
                    }
                    File.AppendAllText(logFile, line + Environment.NewLine, Encoding.UTF8);
                }
                catch { }
            }
            Ui(delegate { txtLog.AppendText(line + Environment.NewLine); });
        }

        void KillAcad()
        {
            try { if (acadProc != null && !acadProc.HasExited) acadProc.Kill(); } catch { }
            try { if (fast != null) fast.Cancel(); } catch { }
        }

        void SetBusy(bool busy)
        {
            btnStart.Enabled = !busy;
            btnCancel.Enabled = busy;
        }

        static string Fwd(string p) { return p.Replace('\\', '/'); }

        // ---------------------------------------------------------- شروع
        void OnStart()
        {
            ReadUi();
            Rescan();
            if (jobs.Count == 0) { MessageBox.Show("پوشهٔ اصلی انتخاب نشده یا فایل DWG ندارد.", Text); return; }
            if (S.AcadExe.Length == 0 || !File.Exists(S.AcadExe))
            {
                MessageBox.Show("مسیر acad.exe معتبر نیست. «تشخیص خودکار» را بزنید یا دستی انتخاب کنید.", Text);
                return;
            }
            string baseDir = AppDomain.CurrentDomain.BaseDirectory;
            bool fastMode = S.Mode != "FULL";
            string srcLsp = fastMode ? "" : PluginBuilder.LispPath("DWG2PDF_BATCH_NonDestructive_v10.lsp", "v10.lsp");
            string supLsp = fastMode ? "" : PluginBuilder.LispPath("p2p_launcher_support.lsp", "support.lsp");
            string coreExe = Path.Combine(Path.GetDirectoryName(S.AcadExe), "accoreconsole.exe");
            string plugin = Path.Combine(Settings.DataDir, "P2PCore.dll");
            if (fastMode)
            {
                if (!File.Exists(coreExe))
                {
                    MessageBox.Show("accoreconsole.exe کنار acad.exe پیدا نشد:\n" + coreExe + "\n\nروش «AutoCAD کامل» را انتخاب کنید.", Text);
                    return;
                }
                lblStatus.Text = "در حال آماده‌سازی افزونه ...";
                Application.DoEvents();
                string perr;
                Cursor = Cursors.WaitCursor;
                try { perr = PluginBuilder.Ensure(Path.GetDirectoryName(S.AcadExe), plugin); }
                finally { Cursor = Cursors.Default; }
                lblStatus.Text = "آماده";
                if (perr != null)
                {
                    MessageBox.Show(perr + "\n\nمی‌توانید روش «AutoCAD کامل» را انتخاب کنید.", Text);
                    return;
                }
            }
            else
            {
                if (!File.Exists(srcLsp) || !File.Exists(supLsp))
                {
                    MessageBox.Show("فایل‌های LISP کنار برنامه نیستند:\nDWG2PDF_BATCH_NonDestructive_v10.lsp\np2p_launcher_support.lsp", Text);
                    return;
                }
            }

            S.Save();
            logFile = null;
            txtLog.Clear();
            bar.Pct = 0;
            steps.Reset();
            steps.Set(0, 100);
            tStart = DateTime.Now;
            tick.Start();
            UpdateTimes();
            cancel = false;
            SetBusy(true);
            List<Job> copy = new List<Job>(jobs);
            string root = S.RootDir;
            if (fastMode) worker = new Thread(delegate () { RunFast(copy, coreExe, plugin); });
            else worker = new Thread(delegate () { Run(root, copy, srcLsp, supLsp); });
            worker.IsBackground = true;
            worker.Start();
        }

        // ---------------------------------------------------------- اجرای سریع (بدون پنجره)
        void RunFast(List<Job> list, string coreExe, string plugin)
        {
            string runDir = Path.Combine(Settings.TempBase(), "fast-" + DateTime.Now.ToString("yyyyMMdd-HHmmss"));
            try
            {
                Directory.CreateDirectory(runDir);
                AppendLog("حالت سریع (بدون پنجره)   پوشه‌ها: " + list.Count + "   کاغذ: " + (S.Paper == "AUTO" ? "متناسب" : S.Paper));
                fast = new FastEngine(S, delegate (string m) { AppendLog(m); }, coreExe, plugin, runDir);
                int total = list.Count;
                int ok = fast.RunAll(list, delegate (int stage, double f, string txt)
                {
                    Ui(delegate { steps.Set(stage, 100.0 * f); if (txt != null) lblStatus.Text = txt; });
                });
                if (cancel) AppendLog("لغو شد.");
                AppendLog("پایان. موفق: " + ok + "  ناموفق: " + (total - ok));
                Ui(delegate { if (!cancel) steps.FinishAll(); lblStatus.Text = "پایان"; });
            }
            catch (Exception ex)
            {
                AppendLog("✗ خطا: " + ex.Message);
            }
            finally
            {
                if (!S.KeepRunFiles)
                {
                    try { Directory.Delete(runDir, true); } catch { }
                }
                Ui(delegate { UpdateTimes(); tick.Stop(); SetBusy(false); });
            }
        }

        // ---------------------------------------------------------- اجرا
        void Run(string root, List<Job> list, string srcLsp, string supLsp)
        {
            DateTime started = DateTime.Now.AddSeconds(-1);
            string runDir = Path.Combine(Settings.TempBase(), "run-" + DateTime.Now.ToString("yyyyMMdd-HHmmss"));
            try
            {
                Directory.CreateDirectory(runDir);
                string engine = Path.Combine(runDir, "engine.lsp");
                string flag = Path.Combine(runDir, "done.flag");
                string sl = Path.Combine(runDir, "secureload.old");
                string boot = Path.Combine(runDir, "boot.scr");

                // نسخهٔ موتور: LISP شما + تنظیمات انتخابی + بخش اجرای بی‌صدا
                Encoding latin1 = Encoding.GetEncoding(28591);
                string src = File.ReadAllText(srcLsp, latin1);
                string paperVal = S.Paper == "AUTO" ? "nil" : "\"" + S.Paper + "\"";
                src = Regex.Replace(src, @"\(setq p2p:paper\s+(""[^""]*""|nil)\)", "(setq p2p:paper " + paperVal + ")");
                src = Regex.Replace(src, @"\(setq p2p:keep\s+(T|nil)\)", "(setq p2p:keep " + (S.KeepLayouts ? "T" : "nil") + ")");
                File.WriteAllText(engine, src + "\r\n" + File.ReadAllText(supLsp, latin1), latin1);

                string[] bootLines = new string[] {
                    "(setvar \"FILEDIA\" 0)",
                    "(setvar \"CMDECHO\" 0)",
                    "(progn (setq f (open \"" + Fwd(sl) + "\" \"w\")) (write-line (itoa (getvar \"SECURELOAD\")) f) (close f) (vl-catch-all-apply 'setvar (list \"SECURELOAD\" 0)))",
                    "(load \"" + Fwd(engine) + "\")",
                    "(p2p:headless \"" + Fwd(root) + "\" \"" + Fwd(engine) + "\" \"" + Fwd(flag) + "\" \"" + Fwd(sl) + "\")"
                };
                File.WriteAllText(boot, string.Join("\r\n", bootLines) + "\r\n", Encoding.Default);

                string args = "/nologo /b \"" + boot + "\"";
                if (S.ExtraArgs.Length > 0) args += " " + S.ExtraArgs;
                AppendLog("پوشه‌ها: " + list.Count + "   کاغذ: " + (S.Paper == "AUTO" ? "متناسب" : S.Paper));
                AppendLog("اجرای AutoCAD ...");
                ProcessStartInfo psi = new ProcessStartInfo(S.AcadExe, args);
                psi.UseShellExecute = false;
                psi.WorkingDirectory = Path.GetDirectoryName(S.AcadExe);
                acadProc = Process.Start(psi);

                DateTime t0 = DateTime.Now;
                int lastDone = -1;
                bool finished = false;
                while (!cancel)
                {
                    if (File.Exists(flag)) { finished = true; break; }
                    int done = 0;
                    foreach (Job j in list) if (j.IsDone(started)) done++;
                    if (done != lastDone)
                    {
                        lastDone = done;
                        int d = done;
                        Ui(delegate { steps.Set(1, 100.0 * d / list.Count); steps.Set(2, 100.0 * d / list.Count); lblStatus.Text = d + " / " + list.Count + " پوشه"; });
                    }
                    if (acadProc != null && acadProc.HasExited && (DateTime.Now - t0).TotalSeconds > 40 && !File.Exists(flag))
                    {
                        AppendLog("✗ AutoCAD پیش از پایان کار بسته شد.");
                        break;
                    }
                    Thread.Sleep(1500);
                }

                if (finished)
                {
                    string status = "";
                    try { status = File.ReadAllText(flag, Encoding.Default).Trim(); } catch { }
                    if (status.StartsWith("ERROR")) AppendLog("✗ " + status);
                    Thread.Sleep(3000); // فرصت پایان ذخیره‌سازی
                    int ok = 0;
                    int coverIdx = 0;
                    foreach (Job j in list)
                    {
                        try
                        {
                            if (j.LispPdf != null && j.LispPdf != j.Expected && File.Exists(j.LispPdf) && File.GetLastWriteTime(j.LispPdf) >= started)
                            {
                                if (File.Exists(j.Expected)) File.Delete(j.Expected);
                                File.Move(j.LispPdf, j.Expected);
                            }
                        }
                        catch (Exception ex) { AppendLog("! تغییر نام PDF ناموفق: " + ex.Message); }
                        try
                        {
                            if (j.Covers != null && j.Covers.Length > 0 && File.Exists(j.Expected) && File.GetLastWriteTime(j.Expected) >= started)
                            {
                                AppendLog("کاور: " + j.Covers.Length + " فایل Word/Excel — " + j.Folder);
                                CoverBuilder.Apply(j.Covers, j.Expected, Path.Combine(runDir, "cover" + (coverIdx++).ToString(CultureInfo.InvariantCulture)), AppendLog);
                            }
                        }
                        catch (Exception ex) { AppendLog("! کاور ناموفق: " + ex.Message); }
                        if (j.IsDone(started)) { ok++; AppendLog("✓ " + j.Expected); }
                        else AppendLog("✗ PDF ساخته نشد: " + j.Folder);
                    }
                    AppendLog("پایان. موفق: " + ok + "  ناموفق: " + (list.Count - ok));
                    Ui(delegate { steps.FinishAll(); lblStatus.Text = "پایان"; });
                }
                else if (cancel) AppendLog("لغو شد.");

                // بستن AutoCAD
                try
                {
                    if (acadProc != null && !acadProc.HasExited)
                    {
                        acadProc.CloseMainWindow();
                        if (!acadProc.WaitForExit(8000)) acadProc.Kill();
                    }
                }
                catch { }
            }
            catch (Exception ex)
            {
                AppendLog("✗ خطا: " + ex.Message);
            }
            finally
            {
                if (!S.KeepRunFiles)
                {
                    try { Directory.Delete(runDir, true); } catch { }
                }
                Ui(delegate { UpdateTimes(); tick.Stop(); SetBusy(false); });
            }
        }
    }
}
