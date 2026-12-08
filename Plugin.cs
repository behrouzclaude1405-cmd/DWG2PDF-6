// DWG2PDF Core plugin - اجرا داخل accoreconsole (بدون پنجرهٔ AutoCAD)
// منطق LISP نسخهٔ V10: تشخیص کادر نقشه‌ها، ساخت/استفادهٔ مجدد از Layoutهای ۰۰۱، ۰۰۲، ...، تنظیم Model.
// دستورها: P2PPREP (یک DWG با چند کادر)  و  P2PMODEL (تنظیم Model برای PDF ترکیبی پوشه).
// سازگار با C# 5؛ با build.bat و فایل‌های خود AutoCAD (AcCoreMgd.dll, AcDbMgd.dll) کامپایل می‌شود.
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Text;
using System.Text.RegularExpressions;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using Application = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: CommandClass(typeof(Dwg2PdfCore.Commands))]

namespace Dwg2PdfCore
{
    // مستطیل (minx miny maxx maxy)
    class Rc
    {
        public double X0, Y0, X1, Y1;
        public Rc(double a, double b, double c, double d) { X0 = a; Y0 = b; X1 = c; Y1 = d; }
        public double W { get { return X1 - X0; } }
        public double H { get { return Y1 - Y0; } }
        public double Area { get { return (X1 - X0) * (Y1 - Y0); } }
        public double Get(int k) { return k == 0 ? X0 : (k == 1 ? Y0 : (k == 2 ? X1 : Y1)); }

        public static Rc Union(List<Rc> l)
        {
            Rc u = new Rc(l[0].X0, l[0].Y0, l[0].X1, l[0].Y1);
            for (int i = 1; i < l.Count; i++)
            {
                u.X0 = Math.Min(u.X0, l[i].X0); u.Y0 = Math.Min(u.Y0, l[i].Y0);
                u.X1 = Math.Max(u.X1, l[i].X1); u.Y1 = Math.Max(u.Y1, l[i].Y1);
            }
            return u;
        }
    }

    class PageResult
    {
        public string Method;
        public List<Rc> Pages;
        public PageResult(string m, List<Rc> p) { Method = m; Pages = p; }
        public double TotalArea()
        {
            double a = 0;
            foreach (Rc r in Pages) a += r.Area;
            return a;
        }
    }

    class Item
    {
        public Entity E;
        public string Layer;
    }

    public class Commands
    {
        [CommandMethod("P2PPREP")]
        public static void Prep() { Execute(false); }

        [CommandMethod("P2PMODEL")]
        public static void ModelCmd() { Execute(true); }

        // همهٔ رنگ‌ها را روی نسخهٔ کار تک‌رنگ می‌کند (فقط برای چاپ؛ هرگز روی فایل اصلی ذخیره نمی‌شود)
        [CommandMethod("P2PMONO")]
        public static void MonoCmd()
        {
            try
            {
                ReadJob();
                Document doc = Application.DocumentManager.MdiActiveDocument;
                HostApplicationServices.WorkingDatabase = doc.Database;
                Mono(doc.Database);
            }
            catch (System.Exception ex) { Status("WARN mono: " + ex.Message); }
        }

        // رنگ لایه‌ها = ۷ و رنگ صریح (True Color / Color Book / ACI) همهٔ اشیا = ByLayer.
        // monochrome.ctb روی رنگ‌های True Color اثر نمی‌گذارد؛ با این کار همه سیاه چاپ می‌شوند.
        static void Mono(Database db)
        {
            int layers = 0, ents = 0, bad = 0;
            Autodesk.AutoCAD.Colors.Color aci7 = Autodesk.AutoCAD.Colors.Color.FromColorIndex(Autodesk.AutoCAD.Colors.ColorMethod.ByAci, 7);
            Autodesk.AutoCAD.Colors.Color byLayer = Autodesk.AutoCAD.Colors.Color.FromColorIndex(Autodesk.AutoCAD.Colors.ColorMethod.ByLayer, 256);
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                LayerTable lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
                foreach (ObjectId id in lt)
                {
                    try
                    {
                        LayerTableRecord l = (LayerTableRecord)tr.GetObject(id, OpenMode.ForWrite);
                        if (l.IsLocked) l.IsLocked = false;
                        if (l.Color.ColorMethod != Autodesk.AutoCAD.Colors.ColorMethod.ByAci || l.Color.ColorIndex != 7)
                        {
                            l.Color = aci7;
                            layers++;
                        }
                    }
                    catch (System.Exception) { bad++; }
                }
                BlockTable bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
                foreach (ObjectId bid in bt)
                {
                    BlockTableRecord btr = null;
                    try { btr = (BlockTableRecord)tr.GetObject(bid, OpenMode.ForRead); }
                    catch (System.Exception) { continue; }
                    if (btr.IsFromExternalReference || btr.IsFromOverlayReference) continue;
                    foreach (ObjectId eid in btr)
                    {
                        try
                        {
                            Entity en = tr.GetObject(eid, OpenMode.ForRead) as Entity;
                            if (en == null) continue;
                            Autodesk.AutoCAD.Colors.ColorMethod cm = en.Color.ColorMethod;
                            if (cm == Autodesk.AutoCAD.Colors.ColorMethod.ByLayer || cm == Autodesk.AutoCAD.Colors.ColorMethod.ByBlock) continue;
                            en.UpgradeOpen();
                            en.Color = byLayer;
                            ents++;
                        }
                        catch (System.Exception) { bad++; }
                    }
                }
                tr.Commit();
            }
            Status("MONO layers=" + layers + " entities=" + ents + " skipped=" + bad);
        }

        // ------------------------------------------------------------ job / status
        static Dictionary<string, string> job;

        static void ReadJob()
        {
            job = new Dictionary<string, string>();
            string path = Environment.GetEnvironmentVariable("P2P_JOB");
            if (string.IsNullOrEmpty(path) || !File.Exists(path)) throw new System.Exception("P2P_JOB not set");
            foreach (string line in File.ReadAllLines(path, Encoding.UTF8))
            {
                int i = line.IndexOf('=');
                if (i > 0) job[line.Substring(0, i).Trim()] = line.Substring(i + 1).Trim();
            }
        }

        static string J(string k, string def)
        {
            string v;
            return (job != null && job.TryGetValue(k, out v) && v.Length > 0) ? v : def;
        }

        static void Status(string text)
        {
            try
            {
                string p = J("status", "");
                if (p.Length > 0) File.AppendAllText(p, text + "\r\n", Encoding.UTF8);
            }
            catch (System.Exception) { }
        }

        static void Execute(bool model)
        {
            try
            {
                ReadJob();
                Document doc = Application.DocumentManager.MdiActiveDocument;
                Database db = doc.Database;
                HostApplicationServices.WorkingDatabase = db;
                if (model) DoModel(db); else DoSingle(db, doc.Name);
            }
            catch (System.Exception ex)
            {
                Status("ERROR " + ex.GetType().Name + ": " + ex.Message);
            }
        }

        // ------------------------------------------------------------ page detection
        static Rc PtsBox(List<Point3d> pts)
        {
            if (pts.Count == 0) return null;
            double x0 = pts[0].X, y0 = pts[0].Y, x1 = x0, y1 = y0;
            foreach (Point3d p in pts)
            {
                x0 = Math.Min(x0, p.X); y0 = Math.Min(y0, p.Y);
                x1 = Math.Max(x1, p.X); y1 = Math.Max(y1, p.Y);
            }
            return new Rc(x0, y0, x1, y1);
        }

        static Rc ExtBox(Entity e)
        {
            try
            {
                Extents3d x = e.GeometricExtents;
                return new Rc(x.MinPoint.X, x.MinPoint.Y, x.MaxPoint.X, x.MaxPoint.Y);
            }
            catch (System.Exception) { return null; }
        }

        static Rc BlockBox(ObjectId btrId, int depth, Transaction tr, Dictionary<ObjectId, Rc> cache)
        {
            Rc c;
            if (cache.TryGetValue(btrId, out c)) return c;
            Rc res = null;
            if (depth < 4)
            {
                BlockTableRecord btr = tr.GetObject(btrId, OpenMode.ForRead) as BlockTableRecord;
                if (btr != null)
                {
                    List<Rc> boxes = new List<Rc>();
                    foreach (ObjectId id in btr)
                    {
                        Entity e = tr.GetObject(id, OpenMode.ForRead) as Entity;
                        if (e == null || e is AttributeDefinition || e is AttributeReference) continue;
                        Rc b = EntBox(e, depth + 1, tr, cache);
                        if (b != null) boxes.Add(b);
                    }
                    if (boxes.Count > 0) res = Rc.Union(boxes);
                }
            }
            cache[btrId] = res;
            return res;
        }

        // مثل p2p:ebox در LISP: فقط همین انواع؛ متن فقط در سطح اول و فقط نقطهٔ درج
        static Rc EntBox(Entity e, int depth, Transaction tr, Dictionary<ObjectId, Rc> cache)
        {
            if (e is Line || e is Polyline || e is Polyline2d || e is Polyline3d || e is Circle ||
                e is Arc || e is Ellipse || e is Solid || e is Trace || e is Spline || e is DBPoint)
                return ExtBox(e);
            if (depth == 0 && e is DBText)
            {
                Point3d p = ((DBText)e).Position;
                return new Rc(p.X, p.Y, p.X, p.Y);
            }
            if (depth == 0 && e is MText)
            {
                Point3d p = ((MText)e).Location;
                return new Rc(p.X, p.Y, p.X, p.Y);
            }
            BlockReference br = e as BlockReference;
            if (br != null)
            {
                Rc bb = BlockBox(br.BlockTableRecord, depth, tr, cache);
                if (bb == null) return null;
                Matrix3d m = br.BlockTransform;
                List<Point3d> pts = new List<Point3d>();
                pts.Add(new Point3d(bb.X0, bb.Y0, 0).TransformBy(m));
                pts.Add(new Point3d(bb.X1, bb.Y0, 0).TransformBy(m));
                pts.Add(new Point3d(bb.X1, bb.Y1, 0).TransformBy(m));
                pts.Add(new Point3d(bb.X0, bb.Y1, 0).TransformBy(m));
                return PtsBox(pts);
            }
            return null;
        }

        static bool Near(double a, double b, double tol) { return Math.Abs(a - b) <= tol; }

        // مستطیل بستهٔ موازی محور با ۴ گوشه (LWPOLYLINE) یا null
        static Rc RectBox(Polyline pl)
        {
            int n = pl.NumberOfVertices;
            List<Point2d> pts = new List<Point2d>();
            for (int i = 0; i < n; i++) pts.Add(pl.GetPoint2dAt(i));
            if (n == 5 && Near(pts[0].X, pts[4].X, 1e-6) && Near(pts[0].Y, pts[4].Y, 1e-6))
            {
                pts.RemoveAt(4); n = 4;
            }
            else if (!(n == 4 && pl.Closed)) return null;
            if (n != 4) return null;
            double x0 = pts[0].X, y0 = pts[0].Y, x1 = x0, y1 = y0;
            foreach (Point2d p in pts)
            {
                x0 = Math.Min(x0, p.X); y0 = Math.Min(y0, p.Y);
                x1 = Math.Max(x1, p.X); y1 = Math.Max(y1, p.Y);
            }
            double w = x1 - x0, h = y1 - y0;
            if (w <= 0 || h <= 0) return null;
            double tol = 1e-6 * Math.Max(w, h);
            List<int> combos = new List<int>();
            foreach (Point2d p in pts)
            {
                int ix = Near(p.X, x0, tol) ? 0 : (Near(p.X, x1, tol) ? 1 : -1);
                int iy = Near(p.Y, y0, tol) ? 0 : (Near(p.Y, y1, tol) ? 1 : -1);
                if (ix < 0 || iy < 0) return null;
                int c = 2 * ix + iy;
                if (!combos.Contains(c)) combos.Add(c);
            }
            return combos.Count == 4 ? new Rc(x0, y0, x1, y1) : null;
        }

        static bool Inside(Rc r, Rc k)
        {
            double tol = 1e-6 * Math.Max(k.W, k.H);
            return r.X0 >= k.X0 - tol && r.Y0 >= k.Y0 - tol && r.X1 <= k.X1 + tol && r.Y1 <= k.Y1 + tol;
        }

        static List<Rc> Outer(List<Rc> rects)
        {
            List<Rc> sorted = new List<Rc>(rects);
            sorted.Sort(delegate (Rc a, Rc b) { return b.Area.CompareTo(a.Area); });
            List<Rc> kept = new List<Rc>();
            foreach (Rc r in sorted)
            {
                bool inside = false;
                foreach (Rc k in kept) { if (Inside(r, k)) { inside = true; break; } }
                if (!inside) kept.Add(r);
            }
            if (kept.Count == 0) return null;
            double amax = 0;
            foreach (Rc r in kept) amax = Math.Max(amax, r.Area);
            List<Rc> lim = new List<Rc>();
            foreach (Rc r in kept) { if (r.Area >= 0.05 * amax) lim.Add(r); }
            List<Rc> good = new List<Rc>();
            foreach (Rc r in lim)
            {
                double l = Math.Max(r.W, r.H), s = Math.Min(r.W, r.H);
                double asp = l / s;
                if (asp >= 1.1 && asp <= 2.2) good.Add(r);
            }
            return good.Count > 0 ? good : lim;
        }

        static bool Lt(Rc a, Rc b, int[] ord)
        {
            foreach (int k in ord)
            {
                double va = a.Get(k), vb = b.Get(k);
                if (va < vb) return true;
                if (va > vb) return false;
            }
            return false;
        }

        static List<List<Rc>> Cluster(List<Rc> boxes, int ix, double tol)
        {
            int[] ord = ix == 0 ? new int[] { 0, 1, 2, 3 } : new int[] { 1, 0, 3, 2 };
            List<Rc> sorted = new List<Rc>(boxes);
            sorted.Sort(delegate (Rc a, Rc b) { return Lt(a, b, ord) ? -1 : (Lt(b, a, ord) ? 1 : 0); });
            List<List<Rc>> groups = new List<List<Rc>>();
            List<Rc> cur = null;
            double cmax = 0;
            foreach (Rc b in sorted)
            {
                if (cur != null && b.Get(ix) <= cmax + tol)
                {
                    cur.Add(b);
                    cmax = Math.Max(cmax, b.Get(ix + 2));
                }
                else
                {
                    if (cur != null) groups.Add(cur);
                    cur = new List<Rc>();
                    cur.Add(b);
                    cmax = b.Get(ix + 2);
                }
            }
            if (cur != null) groups.Add(cur);
            return groups;
        }

        static List<Rc> Pages(List<Rc> boxes, bool drop)
        {
            Rc u = Rc.Union(boxes);
            double tol = 1e-4 * (u.X1 - u.X0);
            List<Rc> pages = new List<Rc>();
            foreach (List<Rc> g in Cluster(boxes, 0, tol))
            {
                List<Rc> col = new List<Rc>();
                foreach (List<Rc> h in Cluster(g, 1, tol)) col.Add(Rc.Union(h));
                col.Sort(delegate (Rc a, Rc b) { return b.Y0.CompareTo(a.Y0); });
                pages.AddRange(col);
            }
            if (!drop) return pages;
            double mw = 0, mh = 0;
            foreach (Rc r in pages) { mw = Math.Max(mw, r.W); mh = Math.Max(mh, r.H); }
            List<Rc> keep = new List<Rc>();
            foreach (Rc r in pages) { if (r.W >= 0.2 * mw || r.H >= 0.2 * mh) keep.Add(r); }
            return keep;
        }

        class Row { public Rc U; public List<Rc> M = new List<Rc>(); }

        // ترتیب شماره‌گذاری: ستون‌ها از چپ به راست (اولویت افقی)، در هر ستون از بالا به پایین
        static List<Rc> Order(List<Rc> pages)
        {
            List<Rc> sorted = new List<Rc>(pages);
            sorted.Sort(delegate (Rc a, Rc b) { return a.X0.CompareTo(b.X0); });
            List<Row> cols = new List<Row>();
            foreach (Rc r in sorted)
            {
                Row hit = null;
                foreach (Row col in cols)
                {
                    if (hit != null) break;
                    double ov = Math.Min(r.X1, col.U.X1) - Math.Max(r.X0, col.U.X0);
                    if (ov > 0.3 * Math.Min(r.W, col.U.W)) hit = col;
                }
                if (hit != null)
                {
                    hit.M.Add(r);
                    hit.U = new Rc(Math.Min(hit.U.X0, r.X0), Math.Min(hit.U.Y0, r.Y0),
                                   Math.Max(hit.U.X1, r.X1), Math.Max(hit.U.Y1, r.Y1));
                }
                else
                {
                    Row nc = new Row();
                    nc.U = new Rc(r.X0, r.Y0, r.X1, r.Y1);
                    nc.M.Add(r);
                    cols.Add(nc);
                }
            }
            cols.Sort(delegate (Row a, Row b) { return a.U.X0.CompareTo(b.U.X0); });
            List<Rc> outList = new List<Rc>();
            foreach (Row col in cols)
            {
                col.M.Sort(delegate (Rc a, Rc b) { return b.Y1.CompareTo(a.Y1); });
                outList.AddRange(col.M);
            }
            return outList;
        }

        static HashSet<string> HiddenLayers(Database db, Transaction tr)
        {
            HashSet<string> h = new HashSet<string>();
            LayerTable lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
            foreach (ObjectId id in lt)
            {
                LayerTableRecord l = (LayerTableRecord)tr.GetObject(id, OpenMode.ForRead);
                if (l.IsOff || l.IsFrozen) h.Add(l.Name.ToUpperInvariant());
            }
            return h;
        }

        static PageResult Detect(Database db, Transaction tr)
        {
            HashSet<string> hidden = HiddenLayers(db, tr);
            Dictionary<ObjectId, Rc> cache = new Dictionary<ObjectId, Rc>();
            List<Item> all = new List<Item>();
            BlockTableRecord ms = (BlockTableRecord)tr.GetObject(SymbolUtilityServices.GetBlockModelSpaceId(db), OpenMode.ForRead);
            foreach (ObjectId id in ms)
            {
                Entity e = tr.GetObject(id, OpenMode.ForRead) as Entity;
                if (e == null) continue;
                if (e is Xline || e is Ray || e is Viewport || e is AttributeReference) continue;
                string ly = e.Layer.ToUpperInvariant();
                if (hidden.Contains(ly)) continue;
                Item it = new Item();
                it.E = e; it.Layer = ly;
                all.Add(it);
            }
            Status("SCANNED " + all.Count);

            List<PageResult> cands = new List<PageResult>();

            // A) لایه‌ای با نام BORDER / FRAME / SHEET / TITLE / PAGE
            List<Rc> boxes = new List<Rc>();
            foreach (Item it in all)
            {
                if (it.Layer.Contains("BORDER") || it.Layer.Contains("FRAME") || it.Layer.Contains("SHEET") ||
                    it.Layer.Contains("TITLE") || it.Layer.Contains("PAGE"))
                {
                    Rc b = EntBox(it.E, 0, tr, cache);
                    if (b != null) boxes.Add(b);
                }
            }
            if (boxes.Count > 0) cands.Add(new PageResult("border layer", Pages(boxes, false)));

            // B) بلوکی که بیشترین مساحت کل را دارد (قاب تکرارشونده)
            Dictionary<string, List<Rc>> grp = new Dictionary<string, List<Rc>>();
            Dictionary<string, double> garea = new Dictionary<string, double>();
            List<string> gorder = new List<string>();
            foreach (Item it in all)
            {
                BlockReference br = it.E as BlockReference;
                if (br == null) continue;
                Rc b = EntBox(br, 0, tr, cache);
                if (b == null) continue;
                string nm = br.Name;
                if (!grp.ContainsKey(nm)) { grp[nm] = new List<Rc>(); garea[nm] = 0; gorder.Add(nm); }
                grp[nm].Add(b);
                garea[nm] += b.Area;
            }
            string best = null; double bestA = 0;
            foreach (string nm in gorder) { if (garea[nm] > bestA) { best = nm; bestA = garea[nm]; } }
            if (best != null) cands.Add(new PageResult("repeated frame block", Pages(grp[best], false)));

            // R) مستطیل‌های بیرونی
            List<Rc> rects = new List<Rc>();
            foreach (Item it in all)
            {
                Polyline pl = it.E as Polyline;
                if (pl == null) continue;
                Rc b = RectBox(pl);
                if (b != null) rects.Add(b);
            }
            if (rects.Count > 0)
            {
                List<Rc> o = Outer(rects);
                if (o != null && o.Count > 0) cands.Add(new PageResult("frame rectangles", o));
            }

            // کاندیدایی که بیشترین مساحت کل صفحه را دارد برنده است
            PageResult win = null; double wa = 0;
            foreach (PageResult c in cands)
            {
                if (c.Pages.Count > 0 && c.TotalArea() > wa) { win = c; wa = c.TotalArea(); }
            }
            if (win == null)
            {
                List<Rc> ab = new List<Rc>();
                foreach (Item it in all)
                {
                    Rc b = EntBox(it.E, 0, tr, cache);
                    if (b != null) ab.Add(b);
                }
                if (ab.Count > 0) win = new PageResult("all objects", Pages(ab, true));
            }
            return win;
        }

        // ------------------------------------------------------------ plot settings
        static readonly string[] SzNames = new string[] { "A4", "A3", "A2", "A1", "A0" };
        static readonly double[] SzLong = new double[] { 297.0, 420.0, 594.0, 841.0, 1189.0 };
        static readonly double[] SzShort = new double[] { 210.0, 297.0, 420.0, 594.0, 841.0 };

        static string PickPlotter(PlotSettingsValidator psv)
        {
            string[] want = new string[] { "AUTOCAD PDF (HIGH QUALITY PRINT).PC3", "DWG TO PDF.PC3" };
            System.Collections.Specialized.StringCollection names = psv.GetPlotDeviceList();
            foreach (string w in want)
                foreach (string n in names)
                    if (n.ToUpperInvariant() == w) return n;
            return null;
        }

        // ISO_full_bleed_A3_(420.00_x_297.00_MM) ؛ در غیر این صورت ISO_A3_(...)
        static string FindMedia(PlotSettingsValidator psv, PlotSettings ps, string sz)
        {
            System.Collections.Specialized.StringCollection names = psv.GetCanonicalMediaNameList(ps);
            for (int pass = 1; pass <= 2; pass++)
            {
                foreach (string n in names)
                {
                    string u = n.ToUpperInvariant();
                    if (!u.Contains("_" + sz + "_(")) continue;
                    if (u.Contains("EXPAND") || u.Contains("ARCH")) continue;
                    bool fb = u.Contains("FULL_BLEED");
                    if ((pass == 1) == fb) return n;
                }
            }
            return null;
        }

        static double[] MediaDims(string media)
        {
            Match m = Regex.Match(media.ToUpperInvariant(), @"\(([0-9.]+)_X_([0-9.]+)");
            if (!m.Success) return null;
            return new double[] {
                double.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture),
                double.Parse(m.Groups[2].Value, CultureInfo.InvariantCulture) };
        }

        static void Apply(Layout lay, PlotSettingsValidator psv, string plotter, string sz, double w, double h, string ctb, bool autoRot)
        {
            psv.SetPlotConfigurationName(lay, plotter, null);
            psv.RefreshLists(lay);
            string media = FindMedia(psv, lay, sz);
            if (media == null) throw new System.Exception("paper size " + sz + " not found for " + plotter);
            psv.SetCanonicalMediaName(lay, media);
            psv.SetPlotPaperUnits(lay, PlotPaperUnit.Millimeters);
            double[] md = MediaDims(media);
            int rot = 0;
            if (autoRot)
            {
                if (md == null) md = new double[] { 420.0, 297.0 };
                rot = ((md[0] >= md[1]) == (w >= h)) ? 0 : 1;
            }
            psv.SetPlotRotation(lay, rot == 0 ? PlotRotation.Degrees000 : PlotRotation.Degrees090);
            psv.SetPlotType(lay, Autodesk.AutoCAD.DatabaseServices.PlotType.Extents);
            psv.SetUseStandardScale(lay, true);
            psv.SetStdScaleType(lay, StdScaleType.ScaleToFit);
            psv.SetPlotCentered(lay, true);
            lay.PlotPlotStyles = true;
            psv.SetCurrentStyleSheet(lay, ctb);
            // ShowPlotStyles عمداً تغییر نمی‌کند (روشن‌کردنش نمایش لایه‌ها را سفید/تک‌رنگ می‌کند)
            try { lay.PlotViewportBorders = false; } catch (System.Exception) { }
        }

        // ------------------------------------------------------------ Zoom Extents در فضای کاغذ، Layout خالی، Purge
        static void ZoomPaper(Database db, LayoutManager lm, string ln)
        {
            try
            {
                using (Transaction tr = db.TransactionManager.StartTransaction())
                {
                    Layout lay = (Layout)tr.GetObject(lm.GetLayoutId(ln), OpenMode.ForRead);
                    BlockTableRecord ps = (BlockTableRecord)tr.GetObject(lay.BlockTableRecordId, OpenMode.ForRead);
                    Viewport ov = null;
                    List<Rc> boxes = new List<Rc>();
                    foreach (ObjectId id in ps)
                    {
                        Entity e = tr.GetObject(id, OpenMode.ForRead) as Entity;
                        if (e == null) continue;
                        Viewport v = e as Viewport;
                        if (v != null && v.Number == 1) { ov = v; continue; }
                        Rc b = ExtBox(e);
                        if (b != null) boxes.Add(b);
                    }
                    if (ov != null && boxes.Count > 0)
                    {
                        Rc u = Rc.Union(boxes);
                        double aspect = ov.Height > 0 ? ov.Width / ov.Height : 1.0;
                        double vh = Math.Max(u.H, u.W / aspect);
                        if (vh > 0)
                        {
                            ov.UpgradeOpen();
                            ov.ViewCenter = new Point2d((u.X0 + u.X1) / 2.0, (u.Y0 + u.Y1) / 2.0);
                            ov.ViewHeight = vh;
                        }
                    }
                    tr.Commit();
                }
            }
            catch (System.Exception ex) { Status("WARN zoom " + ln + ": " + ex.Message); }
        }

        // Layoutهای پیش‌فرض خالی (Layout1، Layout2، ...) که فقط Viewport دارند حذف شوند
        static void RemoveEmptyDefaults(Database db, LayoutManager lm)
        {
            foreach (string nm in LayoutNames(db))
            {
                if (!Regex.IsMatch(nm.ToUpperInvariant(), @"^LAYOUT[0-9]+$")) continue;
                bool empty = true;
                try
                {
                    using (Transaction tr = db.TransactionManager.StartTransaction())
                    {
                        Layout lay = (Layout)tr.GetObject(lm.GetLayoutId(nm), OpenMode.ForRead);
                        BlockTableRecord ps = (BlockTableRecord)tr.GetObject(lay.BlockTableRecordId, OpenMode.ForRead);
                        foreach (ObjectId id in ps)
                        {
                            if (!(tr.GetObject(id, OpenMode.ForRead) is Viewport)) { empty = false; break; }
                        }
                        tr.Commit();
                    }
                    if (empty) { lm.DeleteLayout(nm); Status("REMOVED " + nm); }
                }
                catch (System.Exception) { }
            }
        }

        static void AddPurgeable(ObjectIdCollection ids, SymbolTable t, Transaction tr, string[] skip, string keep)
        {
            foreach (ObjectId id in t)
            {
                try
                {
                    SymbolTableRecord r = (SymbolTableRecord)tr.GetObject(id, OpenMode.ForRead);
                    string n = r.Name.ToUpperInvariant();
                    bool sk = (keep != null && n == keep.ToUpperInvariant());
                    foreach (string k in skip) { if (n == k) sk = true; }
                    if (!sk) ids.Add(id);
                }
                catch (System.Exception) { }
            }
        }

        static void AddDict(ObjectIdCollection ids, ObjectId dictId, Transaction tr)
        {
            try
            {
                if (dictId.IsNull) return;
                DBDictionary d = (DBDictionary)tr.GetObject(dictId, OpenMode.ForRead);
                foreach (DBDictionaryEntry e in d) ids.Add(e.Value);
            }
            catch (System.Exception) { }
        }

        // معادل PURGE ALL (چند دور تا موارد تودرتو هم پاک شوند)
        static void PurgeAll(Database db)
        {
            int total = 0;
            for (int round = 0; round < 6; round++)
            {
                int removed = 0;
                try
                {
                    using (Transaction tr = db.TransactionManager.StartTransaction())
                    {
                        ObjectIdCollection ids = new ObjectIdCollection();
                        string[] none = new string[0];
                        BlockTable bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
                        foreach (ObjectId id in bt)
                        {
                            BlockTableRecord b = (BlockTableRecord)tr.GetObject(id, OpenMode.ForRead);
                            if (b.IsLayout || b.IsAnonymous || b.IsFromExternalReference || b.IsFromOverlayReference || b.Name.StartsWith("*")) continue;
                            ids.Add(id);
                        }
                        // لایه‌ها عمداً Purge نمی‌شوند (هیچ لایه‌ای در DWG تغییر نکند)
                        AddPurgeable(ids, (SymbolTable)tr.GetObject(db.LinetypeTableId, OpenMode.ForRead), tr,
                            new string[] { "CONTINUOUS", "BYLAYER", "BYBLOCK" }, null);
                        string tsName = null, dsName = null;
                        try { tsName = ((SymbolTableRecord)tr.GetObject(db.Textstyle, OpenMode.ForRead)).Name; } catch (System.Exception) { }
                        try { dsName = ((SymbolTableRecord)tr.GetObject(db.Dimstyle, OpenMode.ForRead)).Name; } catch (System.Exception) { }
                        AddPurgeable(ids, (SymbolTable)tr.GetObject(db.TextStyleTableId, OpenMode.ForRead), tr, new string[] { "STANDARD" }, tsName);
                        AddPurgeable(ids, (SymbolTable)tr.GetObject(db.DimStyleTableId, OpenMode.ForRead), tr, new string[] { "STANDARD" }, dsName);

                        db.Purge(ids);
                        foreach (ObjectId id in ids)
                        {
                            try
                            {
                                DBObject o = tr.GetObject(id, OpenMode.ForWrite);
                                o.Erase();
                                removed++;
                            }
                            catch (System.Exception) { }
                        }
                        tr.Commit();
                    }
                }
                catch (System.Exception ex) { Status("WARN purge: " + ex.Message); break; }
                total += removed;
                if (removed == 0) break;
            }
            Status("PURGED " + total);
        }

        // ------------------------------------------------------------ Model (برای PDF ترکیبی پوشه)
        static void DoModel(Database db)
        {
            string paper = J("paper", "A3");
            string sz = paper == "AUTO" ? "A3" : paper;
            string ctb = J("ctb", "monochrome.ctb");
            LayoutManager lm = LayoutManager.Current;
            double w = 420.0, h = 297.0;
            try
            {
                w = db.Extmax.X - db.Extmin.X;
                h = db.Extmax.Y - db.Extmin.Y;
                if (!(w > 0 && h > 0)) { w = 420.0; h = 297.0; }
            }
            catch (System.Exception) { }
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                PlotSettingsValidator psv = PlotSettingsValidator.Current;
                string plotter = PickPlotter(psv);
                if (plotter == null) throw new System.Exception("no PDF plotter");
                Layout m = (Layout)tr.GetObject(lm.GetLayoutId("Model"), OpenMode.ForWrite);
                Apply(m, psv, plotter, sz, w, h, ctb, true);
                tr.Commit();
            }
            Status("STAGE mono");
            Mono(db);
            if (J("purge", "1") == "1")
            {
                Status("STAGE purge");
                PurgeAll(db);
            }
            Status("MODEL-OK");
        }

        // ------------------------------------------------------------ Layouts
        static List<string> LayoutNames(Database db)
        {
            List<string> r = new List<string>();
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                DBDictionary ld = (DBDictionary)tr.GetObject(db.LayoutDictionaryId, OpenMode.ForRead);
                foreach (DBDictionaryEntry e in ld) r.Add(e.Key);
                tr.Commit();
            }
            return r;
        }

        static int CountViewports(Transaction tr, Layout lay)
        {
            int n = 0;
            BlockTableRecord ps = (BlockTableRecord)tr.GetObject(lay.BlockTableRecordId, OpenMode.ForRead);
            foreach (ObjectId id in ps)
            {
                if (tr.GetObject(id, OpenMode.ForRead) is Viewport) n++;
            }
            return n;
        }

        static bool IsValid(Database db, LayoutManager lm, string ln)
        {
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                Layout lay = (Layout)tr.GetObject(lm.GetLayoutId(ln), OpenMode.ForRead);
                string sty = (lay.CurrentStyleSheet ?? "").ToUpperInvariant();
                bool ok = CountViewports(tr, lay) >= 2
                    && !string.IsNullOrEmpty(lay.PlotConfigurationName)
                    && lay.PlotType == Autodesk.AutoCAD.DatabaseServices.PlotType.Extents
                    && lay.UseStandardScale && lay.StdScaleType == StdScaleType.ScaleToFit
                    && lay.PlotCentered && lay.PlotPlotStyles
                    && (sty == "MONOCHROME.CTB" || sty == "P2P_MONOCHROME.CTB");
                tr.Commit();
                return ok;
            }
        }

        static void ClearViewports(Database db, LayoutManager lm, string ln)
        {
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                Layout lay = (Layout)tr.GetObject(lm.GetLayoutId(ln), OpenMode.ForRead);
                BlockTableRecord ps = (BlockTableRecord)tr.GetObject(lay.BlockTableRecordId, OpenMode.ForRead);
                List<ObjectId> kill = new List<ObjectId>();
                foreach (ObjectId id in ps)
                {
                    Viewport v = tr.GetObject(id, OpenMode.ForRead) as Viewport;
                    if (v != null && v.Number != 1) kill.Add(id);
                }
                foreach (ObjectId id in kill)
                {
                    DBObject o = tr.GetObject(id, OpenMode.ForWrite);
                    o.Erase();
                }
                tr.Commit();
            }
        }

        static void Configure(Database db, LayoutManager lm, string ln, Rc r, double minlw, string plotter, string paper, string ctb)
        {
            double w = Math.Max(r.W, 1e-6), h = Math.Max(r.H, 1e-6);
            double lw = Math.Max(w, h);
            // اندازهٔ کاغذ: ثابت (مثلاً A3) یا متناسب با بزرگی صفحه
            int pk = -1;
            if (paper != "AUTO")
            {
                for (int i = 0; i < SzNames.Length; i++) if (SzNames[i] == paper) pk = i;
            }
            if (pk < 0)
            {
                double target = 420.0 * (lw / minlw), bestd = double.MaxValue;
                for (int i = 0; i < SzNames.Length; i++)
                {
                    double d = Math.Abs(Math.Log(target / SzLong[i]));
                    if (d < bestd) { bestd = d; pk = i; }
                }
            }
            string sz = SzNames[pk];

            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                Layout lay = (Layout)tr.GetObject(lm.GetLayoutId(ln), OpenMode.ForWrite);
                PlotSettingsValidator psv = PlotSettingsValidator.Current;
                Apply(lay, psv, plotter, sz, w, h, ctb, true);

                // یک Viewport متناسب با نسبت صفحه؛ نمای آن دقیقاً روی کادر (۰٫۳٪ حاشیه)
                double e = 0.003 * Math.Max(w, h);
                double x1 = r.X0 - e, y1 = r.Y0 - e, x2 = r.X1 + e, y2 = r.Y1 + e;
                double vw = 1000.0, vh = vw * ((y2 - y1) / (x2 - x1));
                BlockTableRecord ps = (BlockTableRecord)tr.GetObject(lay.BlockTableRecordId, OpenMode.ForWrite);
                // Viewport پیش‌فرضِ Layout تازه‌ساخته (که کل Model را ریز نشان می‌دهد) بازاستفاده می‌شود؛
                // بدون پاک کردن (پاک کردن در بعضی فایل‌ها کرش می‌داد). Viewport شمارهٔ ۱ همان کاغذ است.
                Viewport vp = null;
                foreach (ObjectId oid in ps)
                {
                    Viewport ov = tr.GetObject(oid, OpenMode.ForRead) as Viewport;
                    if (ov != null && ov.Number != 1) { vp = (Viewport)tr.GetObject(oid, OpenMode.ForWrite); break; }
                }
                if (vp == null)
                {
                    vp = new Viewport();
                    ps.AppendEntity(vp);
                    tr.AddNewlyCreatedDBObject(vp, true);
                }
                vp.CenterPoint = new Point3d(vw / 2.0, vh / 2.0, 0);
                vp.Width = vw;
                vp.Height = vh;
                vp.ViewCenter = new Point2d((x1 + x2) / 2.0, (y1 + y2) / 2.0);
                vp.ViewHeight = y2 - y1;
                vp.On = true;
                tr.Commit();
            }
        }

        static void WriteDsd(string dsd, string dwg, string pdf, List<string> layouts)
        {
            string baseName = Path.GetFileNameWithoutExtension(dwg);
            StringBuilder sb = new StringBuilder();
            sb.AppendLine("[DWF6Version]");
            sb.AppendLine("Ver=1");
            sb.AppendLine("[DWF6MinorVersion]");
            sb.AppendLine("MinorVer=1");
            foreach (string ln in layouts)
            {
                sb.AppendLine("[DWF6Sheet:" + baseName + "-" + ln + "]");
                sb.AppendLine("DWG=" + dwg);
                sb.AppendLine("Layout=" + ln);
                sb.AppendLine("Setup=");
                sb.AppendLine("OriginalSheetPath=" + dwg);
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

        // ------------------------------------------------------------ یک کادر: PDF مستقیم از Model
        static void DoDirectModel(Database db, string dwgPath, Rc r, string paper, string ctb, string plotter)
        {
            LayoutManager lm = LayoutManager.Current;
            string sz = paper == "AUTO" ? "A3" : paper;
            double e = 0.003 * Math.Max(r.W, r.H);
            Status("STAGE model-direct");
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                PlotSettingsValidator psv = PlotSettingsValidator.Current;
                Layout m = (Layout)tr.GetObject(lm.GetLayoutId("Model"), OpenMode.ForWrite);
                Apply(m, psv, plotter, sz, r.W, r.H, ctb, true);
                psv.SetPlotWindowArea(m, new Extents2d(r.X0 - e, r.Y0 - e, r.X1 + e, r.Y1 + e));
                psv.SetPlotType(m, Autodesk.AutoCAD.DatabaseServices.PlotType.Window);
                tr.Commit();
            }
            try { lm.CurrentLayout = "Model"; } catch (System.Exception) { }
            Status("STAGE mono");
            Mono(db);
            if (J("purge", "1") == "1")
            {
                Status("STAGE purge");
                PurgeAll(db);
            }
            List<string> one = new List<string>();
            one.Add("Model");
            WriteDsd(J("dsd", ""), dwgPath, J("pdf", ""), one);
            Status("MODEL-DIRECT");
            Status("DSD-OK");
        }

        // ------------------------------------------------------------ یک DWG با یک یا چند کادر
        static void DoSingle(Database db, string dwgPath)
        {
            string paper = J("paper", "A3");
            string ctb = J("ctb", "monochrome.ctb");
            PageResult pr;
            using (Transaction tr = db.TransactionManager.StartTransaction())
            {
                pr = Detect(db, tr);
                tr.Commit();
            }
            if (pr == null || pr.Pages.Count == 0) { Status("ERROR no page detected"); return; }
            List<Rc> pages = Order(pr.Pages);
            Status("METHOD " + pr.Method);
            Status("PAGES " + pages.Count);

            LayoutManager lm = LayoutManager.Current;
            PlotSettingsValidator psv = PlotSettingsValidator.Current;
            string plotter = PickPlotter(psv);
            if (plotter == null) { Status("ERROR no PDF plotter (DWG To PDF.pc3) found"); return; }

            // نام‌های قدیمی P2P_### به ### تبدیل شود
            foreach (string old in LayoutNames(db))
            {
                if (Regex.IsMatch(old.ToUpperInvariant(), @"^P2P_[0-9]{3}$"))
                {
                    string target = old.Substring(4, 3);
                    if (!lm.LayoutExists(target)) { try { lm.RenameLayout(old, target); } catch (System.Exception) { } }
                }
            }

            // فقط یک کادر در Model: بدون ساخت Layout، مستقیم از Model (پنجرهٔ پلات = همان کادر)
            if (pages.Count == 1)
            {
                DoDirectModel(db, dwgPath, pages[0], paper, ctb, plotter);
                return;
            }

            double minlw = double.MaxValue;
            foreach (Rc r in pages) minlw = Math.Min(minlw, Math.Max(Math.Max(r.W, r.H), 1e-6));

            List<string> names = new List<string>();
            for (int i = 0; i < pages.Count; i++)
            {
                string ln = (i + 1).ToString("000", CultureInfo.InvariantCulture);
                bool exists = lm.LayoutExists(ln);
                if (exists && IsValid(db, lm, ln))
                {
                    Status("REUSED " + ln);
                    names.Add(ln);
                    continue;
                }
                Status("STAGE layout " + ln + (exists ? " clear" : " create"));
                if (!exists) lm.CreateLayout(ln); else ClearViewports(db, lm, ln);
                Status("STAGE layout " + ln + " configure");
                try { lm.CurrentLayout = ln; } catch (System.Exception) { }
                Configure(db, lm, ln, pages[i], minlw, plotter, paper, ctb);
                Status("BUILT " + ln);
                names.Add(ln);
            }
            try { lm.CurrentLayout = "Model"; } catch (System.Exception) { }

            // Layoutهای اضافهٔ قدیمی (شمارهٔ بیشتر از تعداد صفحه‌ها) پاک شوند
            foreach (string nm in LayoutNames(db))
            {
                string u = nm.ToUpperInvariant();
                bool doom = false;
                if (Regex.IsMatch(u, @"^[0-9]{3}$")) doom = int.Parse(u, CultureInfo.InvariantCulture) > pages.Count;
                else if (Regex.IsMatch(u, @"^P2P_[0-9]{3}$")) doom = true;
                if (doom) { try { lm.DeleteLayout(nm); Status("REMOVED " + nm); } catch (System.Exception) { } }
            }

            Status("STAGE remove-empty-layouts");
            RemoveEmptyDefaults(db, lm);
            if (J("zoom", "1") == "1")
            {
                Status("STAGE zoom");
                foreach (string ln in names) ZoomPaper(db, lm, ln);
            }
            if (J("purge", "1") == "1")
            {
                Status("STAGE purge");
                PurgeAll(db);
            }
            Status("STAGE dsd");

            WriteDsd(J("dsd", ""), dwgPath, J("pdf", ""), names);
            Status("DSD-OK");
        }
    }
}
