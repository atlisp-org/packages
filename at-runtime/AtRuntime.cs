using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Net.Http;
using System.Runtime.InteropServices;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.GraphicsInterface;
using Autodesk.AutoCAD.Runtime;
using AcadApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using Polyline = Autodesk.AutoCAD.DatabaseServices.Polyline;
using WinTimer = System.Windows.Forms.Timer;

namespace AtRuntime
{
    internal sealed class CircleSpec
    {
        internal Point3d Center;
        internal double Radius;
        internal short Color;

        internal CircleSpec(double x, double y, double radius, short color)
        {
            Center = new Point3d(x, y, 0.0);
            Radius = Math.Max(radius, 0.0001);
            Color = color;
        }
    }

    internal sealed class LineSpec
    {
        internal Point3d Start;
        internal Point3d End;
        internal short Color;

        internal LineSpec(double x1, double y1, double x2, double y2, short color)
        {
            Start = new Point3d(x1, y1, 0.0);
            End = new Point3d(x2, y2, 0.0);
            Color = color;
        }
    }

    internal sealed class TextSpec
    {
        internal Point3d Position;
        internal double Height;
        internal short Color;
        internal string Value;

        internal TextSpec(double x, double y, double height, short color, string value)
        {
            Position = new Point3d(x, y, 0.0);
            Height = Math.Max(height, 0.001);
            Color = color;
            Value = value ?? "";
        }
    }

    internal sealed class Painter : DrawableOverrule
    {
        private readonly Polyline anchor;
        internal readonly List<CircleSpec> Circles = new List<CircleSpec>();
        internal readonly List<LineSpec> Lines = new List<LineSpec>();
        internal readonly List<TextSpec> Texts = new List<TextSpec>();

        internal Painter(Polyline anchor)
        {
            this.anchor = anchor;
            SetCustomFilter();
        }

        public override bool IsApplicable(RXObject subject)
        {
            return subject.UnmanagedObject == anchor.UnmanagedObject;
        }

        public override int SetAttributes(Drawable drawable, DrawableTraits traits)
        {
            return base.SetAttributes(drawable, traits) | (int)DrawableAttributes.RegenDraw;
        }

        public override bool WorldDraw(Drawable drawable, WorldDraw wd)
        {
            foreach (CircleSpec c in Circles)
            {
                wd.SubEntityTraits.Color = c.Color;
                wd.SubEntityTraits.LineWeight = LineWeight.LineWeight025;
                wd.Geometry.Circle(c.Center, c.Radius, Vector3d.ZAxis);
            }
            foreach (LineSpec l in Lines)
            {
                wd.SubEntityTraits.Color = l.Color;
                wd.SubEntityTraits.LineWeight = LineWeight.LineWeight025;
                using (Point3dCollection pts = new Point3dCollection())
                {
                    pts.Add(l.Start);
                    pts.Add(l.End);
                    wd.Geometry.Polyline(pts, Vector3d.ZAxis, IntPtr.Zero);
                }
            }
            foreach (TextSpec t in Texts)
            {
                wd.SubEntityTraits.Color = t.Color;
                wd.Geometry.Text(t.Position, Vector3d.XAxis, Vector3d.YAxis,
                                 t.Height, 1.0, 0.0, t.Value);
            }
            return true;
        }
    }

    public static class Overlay
    {
        private static Polyline anchor;
        private static Painter painter;
        private static bool added;
        private static bool registered;
        private static bool savedOverruling;
        private static Document overlayDoc;
        private static Document tickDoc;
        private static Document bgDoc;
        private static bool docHooked;
        private static bool modalActive;
        private static long modalSkips;
        private static int cleanupCount;
        private static string lastCleanupReason = "";
        private static long overlayFrames;
        private static long lastFrameMs = -1;
        private static long maxFrameGapMs;
        private static readonly IntegerCollection Viewports = new IntegerCollection();

        private static List<List<CircleSpec>> frames;
        private static int frameIndex;
        private static WinTimer timer;
        private static WinTimer tickTimer;
        private static string tickCallback;
        private static string tickError;
        private static bool tickInTick;
        private static long tickTicks;
        private static readonly HttpClient BgHttp = new HttpClient();
        private static readonly ConcurrentQueue<BgDone> BgDoneQueue = new ConcurrentQueue<BgDone>();
        private static WinTimer bgPump;
        private static int bgActive;
        private static int bgNextId;
        private static int bgLastId;
        private static string bgLastResult;
        private static string bgLastError;
        private static string bgStatus = "idle";
        private static int bgGeneration;
        private static bool paused;
        private static bool finished;
        private static bool inTick;

        [LispFunction("at-runtime-overlay-begin")]
        public static ResultBuffer Begin(ResultBuffer args)
        {
            try
            {
                if (RefreshModalState(true)) return Text("modal");
                return Text(EnsureStarted() ? "ok" : "rejected");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-frame")]
        public static ResultBuffer Frame(ResultBuffer args)
        {
            try
            {
                if (RefreshModalState(true)) return Text("modal");
                if (!EnsureStarted()) return Text("not-started");
                List<double> values = ReadNumbers(args);
                ApplyFrame(ParseCircles(values, 0));
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-start")]
        public static ResultBuffer Start(ResultBuffer args)
        {
            try
            {
                if (RefreshModalState(true)) return Text("modal");
                List<TypedValue> items = new List<TypedValue>();
                foreach (TypedValue tv in args) items.Add(tv);
                if (items.Count < 2) return Text("no-frames");

                int interval = (int)Math.Max(20.0,
                    Math.Round(ToDouble(items[0].Value)));
                List<List<CircleSpec>> nextFrames;
                if (items[1].Value is string spec)
                    nextFrames = ParseFramesString(spec);
                else
                {
                    List<double> values = ReadNumbers(args);
                    if (values.Count < 2) return Text("no-frames");
                    nextFrames = ParseFrames(values, 1);
                }
                if (nextFrames.Count == 0) return Text("no-frames");
                if (!EnsureStarted()) return Text("not-started");

                StopTimer();
                frames = nextFrames;
                frameIndex = 0;
                paused = false;
                finished = false;
                ApplyFrame(frames[0]);

                timer = new WinTimer();
                timer.Interval = interval;
                timer.Tick += OnTick;
                timer.Start();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                StopTimer();
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-pause")]
        public static ResultBuffer Pause(ResultBuffer args)
        {
            if (timer != null && timer.Enabled)
            {
                timer.Stop();
                paused = true;
            }
            return Text(paused ? "paused" : StatusText());
        }

        [LispFunction("at-runtime-overlay-resume")]
        public static ResultBuffer Resume(ResultBuffer args)
        {
            if (timer != null && paused)
            {
                paused = false;
                timer.Start();
            }
            return Text(StatusText());
        }

        [LispFunction("at-runtime-overlay-stop")]
        public static ResultBuffer Stop(ResultBuffer args)
        {
            StopTimer();
            frames = null;
            paused = false;
            finished = false;
            return Text("stopped");
        }

        [LispFunction("at-runtime-tick-start")]
        public static ResultBuffer TickStart(ResultBuffer args)
        {
            try
            {
                List<TypedValue> items = new List<TypedValue>();
                foreach (TypedValue tv in args) items.Add(tv);
                if (items.Count < 2) return Text("need-interval-callback");
                string callback = items[1].Value as string;
                if (string.IsNullOrEmpty(callback))
                    return Text("bad-callback");
                int interval = (int)Math.Max(20.0,
                    Math.Round(ToDouble(items[0].Value)));
                StopTick();
                EnsureLifecycleHooks();
                tickDoc = AcadApp.DocumentManager.MdiActiveDocument;
                tickCallback = callback;
                tickError = null;
                tickTicks = 0;
                tickTimer = new WinTimer();
                tickTimer.Interval = interval;
                tickTimer.Tick += TickHandler;
                tickTimer.Start();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                StopTick();
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-tick-stop")]
        public static ResultBuffer TickStop(ResultBuffer args)
        {
            StopTick();
            return Text("ok");
        }

        [LispFunction("at-runtime-tick-status")]
        public static ResultBuffer TickStatus(ResultBuffer args)
        {
            if (tickError != null) return Text("error: " + tickError);
            return Text((tickTimer != null && tickTimer.Enabled ? "running" : "stopped") +
                        ":ticks=" + tickTicks);
        }

        [LispFunction("at-runtime-bg-get")]
        public static ResultBuffer BgGet(ResultBuffer args)
        {
            try
            {
                string url = FirstText(args, 0);
                if (string.IsNullOrEmpty(url)) return Text("bad-url");
                int id = BgBegin();
                int generation = bgGeneration;
                Task.Run(async () =>
                {
                    string result = null;
                    string error = null;
                    try
                    {
                        result = await BgHttp.GetStringAsync(url).ConfigureAwait(false);
                    }
                    catch (System.Exception ex)
                    {
                        error = ex.Message;
                    }
                    BgFinish(id, result, error, generation);
                });
                return Text(id.ToString(CultureInfo.InvariantCulture));
            }
            catch (System.Exception ex) { return Text("error: " + ex.Message); }
        }

        [LispFunction("at-runtime-bg-download")]
        public static ResultBuffer BgDownload(ResultBuffer args)
        {
            try
            {
                string url = FirstText(args, 0);
                string path = FirstText(args, 1);
                if (string.IsNullOrEmpty(url) || string.IsNullOrEmpty(path))
                    return Text("bad-url-file");
                int id = BgBegin();
                int generation = bgGeneration;
                Task.Run(async () =>
                {
                    string result = null;
                    string error = null;
                    string temp = path + ".part";
                    try
                    {
                        using (HttpResponseMessage response =
                               await BgHttp.GetAsync(url).ConfigureAwait(false))
                        {
                            response.EnsureSuccessStatusCode();
                            using (Stream input = await response.Content
                                   .ReadAsStreamAsync().ConfigureAwait(false))
                            using (FileStream output = new FileStream(
                                temp, FileMode.Create, FileAccess.Write,
                                FileShare.None, 81920, true))
                            {
                                await input.CopyToAsync(output).ConfigureAwait(false);
                            }
                        }
                        if (File.Exists(path)) File.Delete(path);
                        File.Move(temp, path);
                        result = path;
                    }
                    catch (System.Exception ex)
                    {
                        error = ex.Message;
                        try { if (File.Exists(temp)) File.Delete(temp); } catch { }
                    }
                    BgFinish(id, result, error, generation);
                });
                return Text(id.ToString(CultureInfo.InvariantCulture));
            }
            catch (System.Exception ex) { return Text("error: " + ex.Message); }
        }

        [LispFunction("at-runtime-bg-read")]
        public static ResultBuffer BgRead(ResultBuffer args)
        {
            try
            {
                string path = FirstText(args, 0);
                if (string.IsNullOrEmpty(path)) return Text("bad-path");
                int id = BgBegin();
                int generation = bgGeneration;
                Task.Run(() =>
                {
                    string result = null;
                    string error = null;
                    try { result = File.ReadAllText(path, Encoding.UTF8); }
                    catch (System.Exception ex) { error = ex.Message; }
                    BgFinish(id, result, error, generation);
                });
                return Text(id.ToString(CultureInfo.InvariantCulture));
            }
            catch (System.Exception ex) { return Text("error: " + ex.Message); }
        }

        [LispFunction("at-runtime-bg-post")]
        public static ResultBuffer BgPost(ResultBuffer args)
        {
            try
            {
                string url = FirstText(args, 0);
                string body = FirstText(args, 1);
                if (string.IsNullOrEmpty(url)) return Text("bad-url");
                int id = BgBegin();
                int generation = bgGeneration;
                Task.Run(async () =>
                {
                    string result = null;
                    string error = null;
                    try
                    {
                        using (StringContent content = new StringContent(
                            body ?? "", Encoding.UTF8, "application/json"))
                        using (HttpResponseMessage response =
                               await BgHttp.PostAsync(url, content).ConfigureAwait(false))
                        {
                            response.EnsureSuccessStatusCode();
                            result = await response.Content
                                .ReadAsStringAsync().ConfigureAwait(false);
                        }
                    }
                    catch (System.Exception ex) { error = ex.Message; }
                    BgFinish(id, result, error, generation);
                });
                return Text(id.ToString(CultureInfo.InvariantCulture));
            }
            catch (System.Exception ex) { return Text("error: " + ex.Message); }
        }

        [LispFunction("at-runtime-bg-result")]
        public static ResultBuffer BgResult(ResultBuffer args)
        {
            return Text(bgLastError != null ? bgLastError : (bgLastResult ?? ""));
        }

        [LispFunction("at-runtime-bg-last-id")]
        public static ResultBuffer BgLastId(ResultBuffer args)
        {
            return Text(bgLastId.ToString(CultureInfo.InvariantCulture));
        }

        [LispFunction("at-runtime-bg-status")]
        public static ResultBuffer BgStatus(ResultBuffer args)
        {
            return Text(bgActive > 0 ? "running" : bgStatus);
        }

        [LispFunction("at-runtime-bg-cancel")]
        public static ResultBuffer BgCancel(ResultBuffer args)
        {
            CancelBgWork();
            bgStatus = "cancelled";
            return Text("ok");
        }

        private static void CancelBgWork()
        {
            Interlocked.Increment(ref bgGeneration);
            BgDone done;
            while (BgDoneQueue.TryDequeue(out done)) { }
            StopBg();
            bgDoc = null;
        }



        private static int BgBegin()
        {
            int id = Interlocked.Increment(ref bgNextId);
            EnsureLifecycleHooks();
            if (bgDoc == null)
                bgDoc = AcadApp.DocumentManager.MdiActiveDocument;
            Interlocked.Increment(ref bgActive);
            bgStatus = "running";
            EnsureBgPump();
            return id;
        }

        private static void BgFinish(int id, string result, string error, int generation)
        {
            if (generation == Volatile.Read(ref bgGeneration))
                BgDoneQueue.Enqueue(new BgDone { Id = id, Result = result, Error = error });
            Interlocked.Decrement(ref bgActive);
        }

        private static void EnsureBgPump()
        {
            if (bgPump != null) return;
            bgPump = new WinTimer();
            bgPump.Interval = 50;
            bgPump.Tick += BgPumpTick;
            bgPump.Start();
        }

        private static void BgPumpTick(object sender, EventArgs args)
        {
            if (RefreshModalState(false))
            {
                if (Volatile.Read(ref bgActive) == 0 && BgDoneQueue.IsEmpty)
                    StopBg();
                return;
            }
            BgDone done;
            if (!BgDoneQueue.TryDequeue(out done))
            {
                if (Volatile.Read(ref bgActive) == 0) StopBg();
                return;
            }
            bgLastId = done.Id;
            bgLastResult = done.Result;
            bgLastError = done.Error;
            bgStatus = done.Error == null ? "done" : "error";
            try
            {
                AcadApp.Invoke(new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "C:ATRUNTIMEBGDONE")));
            }
            catch (System.Exception ex) { bgLastError = ex.Message; bgStatus = "error"; }
            if (Volatile.Read(ref bgActive) == 0 && BgDoneQueue.IsEmpty) StopBg();
        }

        private static string FirstText(ResultBuffer args, int index)
        {
            int i = 0;
            foreach (TypedValue tv in args)
            {
                if (i == index) return tv.Value as string;
                i++;
            }
            return null;
        }

        private sealed class BgDone
        {
            internal int Id;
            internal string Result;
            internal string Error;
        }

        [LispFunction("at-runtime-overlay-lines")]
        public static ResultBuffer Lines(ResultBuffer args)
        {
            try
            {
                if (RefreshModalState(true)) return Text("modal");
                if (!EnsureStarted()) return Text("not-started");
                List<double> values = ReadNumbers(args);
                painter.Lines.Clear();
                for (int i = 0; i + 4 < values.Count; i += 5)
                {
                    painter.Lines.Add(new LineSpec(
                        values[i], values[i + 1], values[i + 2], values[i + 3],
                        (short)Math.Round(values[i + 4])));
                }
                UpdateTransient();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-text")]
        public static ResultBuffer TextItem(ResultBuffer args)
        {
            try
            {
                if (RefreshModalState(true)) return Text("modal");
                if (!EnsureStarted()) return Text("not-started");
                List<TypedValue> items = new List<TypedValue>();
                foreach (TypedValue tv in args) items.Add(tv);
                if (items.Count < 5) return Text("need-x-y-h-color-text");
                string value = items[4].Value as string;
                if (value == null) return Text("bad-text");
                double x = ToDouble(items[0].Value);
                double y = ToDouble(items[1].Value);
                double height = ToDouble(items[2].Value);
                short color = (short)Math.Round(ToDouble(items[3].Value));
                painter.Texts.Clear();
                string[] lines = value.Replace("\r", "").Split('\n');
                for (int i = 0; i < lines.Length; i++)
                {
                    painter.Texts.Add(new TextSpec(
                        x, y - i * height * 1.25, height, color, lines[i]));
                }
                UpdateTransient();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-stats")]
        public static ResultBuffer Stats(ResultBuffer args)
        {
            RefreshModalState(true);
            return Text("frames=" + overlayFrames +
                        ";max-gap=" + maxFrameGapMs +
                        ";ticks=" + tickTicks +
                        ";bg-active=" + Volatile.Read(ref bgActive) +
                        ";status=" + StatusText() +
                        ";cleanups=" + cleanupCount +
                        ";last-cleanup=" + lastCleanupReason +
                        ";modal=" + (modalActive ? 1 : 0) +
                        ";modal-skips=" + modalSkips);
        }

        [LispFunction("at-runtime-cleanup")]
        public static ResultBuffer Cleanup(ResultBuffer args)
        {
            try
            {
                string reason = FirstText(args, 0);
                if (string.IsNullOrEmpty(reason)) reason = "manual";
                bool hadOverlay = (timer != null || added || anchor != null);
                bool hadTick = (tickTimer != null || tickCallback != null);
                bool hadBg = (bgActive > 0 || bgPump != null);
                StopTimer();
                CloseOverlay();
                StopTick();
                tickDoc = null;
                CancelBgWork();
                bgDoc = null;
                if (hadBg) bgStatus = "cancelled";
                modalActive = IsModalWindowActive();
                if (hadOverlay || hadTick || hadBg)
                    RecordCleanup(reason);
                ReleaseLifecycleHooks();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-end")]
        public static ResultBuffer End(ResultBuffer args)
        {
            try
            {
                StopTimer();
                CloseOverlay();
                UpdateScreen();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-runtime-overlay-status")]
        public static ResultBuffer Status(ResultBuffer args)
        {
            return Text(StatusText());
        }

        private static void OnTick(object sender, EventArgs args)
        {
            if (inTick) return;
            inTick = true;
            try
            {
                if (RefreshModalState(true)) return;
                if (frames == null || paused || finished)
                    return;
                if (overlayDoc != null &&
                    AcadApp.DocumentManager.MdiActiveDocument != overlayDoc)
                {
                    StopTimer();
                    CloseOverlay();
                    RecordCleanup("doc-switch");
                    finished = true;
                    return;
                }
                if (frameIndex + 1 >= frames.Count)
                {
                    StopTimer();
                    finished = true;
                    return;
                }
                frameIndex++;
                ApplyFrame(frames[frameIndex]);
                if (frameIndex + 1 >= frames.Count)
                {
                    StopTimer();
                    finished = true;
                }
            }
            catch
            {
                StopTimer();
                finished = true;
            }
            finally
            {
                inTick = false;
            }
        }

        private static bool EnsureStarted()
        {
            if (anchor != null) return added;
            anchor = new Polyline();
            anchor.AddVertexAt(0, new Point2d(-1.0e7, -1.0e7), 0.0, 0.0, 0.0);
            anchor.AddVertexAt(1, new Point2d(1.0e7, -1.0e7), 0.0, 0.0, 0.0);
            anchor.AddVertexAt(2, new Point2d(1.0e7, 1.0e7), 0.0, 0.0, 0.0);
            anchor.AddVertexAt(3, new Point2d(-1.0e7, 1.0e7), 0.0, 0.0, 0.0);
            anchor.Closed = true;
            painter = new Painter(anchor);
            Overrule.AddOverrule(RXObject.GetClass(typeof(Polyline)), painter, false);
            registered = true;
            savedOverruling = Overrule.Overruling;
            Overrule.Overruling = true;
            added = TransientManager.CurrentTransientManager.AddTransient(
                anchor, TransientDrawingMode.DirectShortTerm, 129, Viewports);
            overlayDoc = AcadApp.DocumentManager.MdiActiveDocument;
            EnsureLifecycleHooks();
            return added;
        }

        private static void EnsureLifecycleHooks()
        {
            if (docHooked) return;
            AcadApp.DocumentManager.DocumentToBeDestroyed += OnDocumentToBeDestroyed;
            AcadApp.DocumentManager.DocumentActivated += OnDocumentActivated;
            docHooked = true;
        }

        private static void ReleaseLifecycleHooks()
        {
            if (!docHooked) return;
            try
            {
                AcadApp.DocumentManager.DocumentToBeDestroyed -= OnDocumentToBeDestroyed;
                AcadApp.DocumentManager.DocumentActivated -= OnDocumentActivated;
            }
            catch { }
            docHooked = false;
        }

        private static bool IsModalWindowActive()
        {
            try
            {
                IntPtr hwnd = AcadApp.MainWindow.Handle;
                if (hwnd != IntPtr.Zero && !IsWindowEnabled(hwnd)) return true;
            }
            catch { }
            return false;
        }

        [DllImport("user32.dll")]
        private static extern bool IsWindowEnabled(IntPtr hWnd);

        private static bool RefreshModalState(bool allowCleanup)
        {
            bool modal = IsModalWindowActive();
            if (modal && allowCleanup &&
                (timer != null || added || anchor != null))
            {
                StopTimer();
                CloseOverlay();
                RecordCleanup("modal");
            }
            modalActive = modal;
            return modal;
        }

        private static void RecordCleanup(string reason)
        {
            cleanupCount++;
            if (!string.IsNullOrEmpty(reason)) lastCleanupReason = reason;
        }

        private static void UpdateTransient()
        {
            if (painter == null || anchor == null || !added) return;
            TransientManager.CurrentTransientManager.UpdateTransient(anchor, Viewports);
            UpdateScreen();
        }

        private static void ApplyFrame(List<CircleSpec> circles)
        {
            if (painter == null || anchor == null || !added) return;
            if (overlayDoc != null &&
                AcadApp.DocumentManager.MdiActiveDocument != overlayDoc)
            {
                CloseOverlay();
                return;
            }
            painter.Circles.Clear();
            painter.Circles.AddRange(circles);
            overlayFrames++;
            long now = Environment.TickCount;
            if (lastFrameMs >= 0)
            {
                long gap = now - lastFrameMs;
                if (gap > maxFrameGapMs) maxFrameGapMs = gap;
            }
            lastFrameMs = now;
            TransientManager.CurrentTransientManager.UpdateTransient(anchor, Viewports);
            UpdateScreen();
        }

        private static double ToDouble(object value)
        {
            if (value is double) return (double)value;
            if (value is int) return (int)value;
            if (value is short) return (short)value;
            if (value is long) return (long)value;
            return Convert.ToDouble(value, CultureInfo.InvariantCulture);
        }

        private static List<List<CircleSpec>> ParseFramesString(string spec)
        {
            List<List<CircleSpec>> result = new List<List<CircleSpec>>();
            string[] parts = spec.Split(';');
            for (int part = 1; part < parts.Length; part++)
            {
                if (part == parts.Length - 1 && parts[part].Length == 0) break;
                List<CircleSpec> frame = new List<CircleSpec>();
                string[] tokens = parts[part].Split(
                    new char[] { ' ', '\t', '\r', '\n' },
                    StringSplitOptions.RemoveEmptyEntries);
                for (int i = 0; i + 3 < tokens.Length; i += 4)
                {
                    frame.Add(new CircleSpec(
                        double.Parse(tokens[i], CultureInfo.InvariantCulture),
                        double.Parse(tokens[i + 1], CultureInfo.InvariantCulture),
                        double.Parse(tokens[i + 2], CultureInfo.InvariantCulture),
                        (short)Math.Round(double.Parse(tokens[i + 3],
                                                        CultureInfo.InvariantCulture))));
                }
                result.Add(frame);
            }
            return result;
        }

        private static List<double> ReadNumbers(ResultBuffer args)
        {
            List<double> values = new List<double>();
            foreach (TypedValue tv in args)
            {
                object v = tv.Value;
                if (v is double) values.Add((double)v);
                else if (v is int) values.Add((int)v);
                else if (v is short) values.Add((short)v);
                else if (v is long) values.Add((long)v);
            }
            return values;
        }

        private static List<CircleSpec> ParseCircles(List<double> values, int start)
        {
            List<CircleSpec> circles = new List<CircleSpec>();
            for (int i = start; i + 3 < values.Count; i += 4)
            {
                if (values[i] < -1.0e20) continue;
                circles.Add(new CircleSpec(
                    values[i], values[i + 1], values[i + 2],
                    (short)Math.Round(values[i + 3])));
            }
            return circles;
        }

        private static List<List<CircleSpec>> ParseFrames(List<double> values, int start)
        {
            List<List<CircleSpec>> result = new List<List<CircleSpec>>();
            List<CircleSpec> current = new List<CircleSpec>();
            for (int i = start; i < values.Count; )
            {
                if (values[i] < -1.0e20)
                {
                    result.Add(current);
                    current = new List<CircleSpec>();
                    i++;
                    continue;
                }
                if (i + 3 >= values.Count) break;
                current.Add(new CircleSpec(
                    values[i], values[i + 1], values[i + 2],
                    (short)Math.Round(values[i + 3])));
                i += 4;
            }
            if (current.Count > 0) result.Add(current);
            return result;
        }

        private static void TickHandler(object sender, EventArgs args)
        {
            if (tickInTick || tickCallback == null) return;
            if (RefreshModalState(false))
            {
                modalSkips++;
                return;
            }
            if (tickDoc != null &&
                AcadApp.DocumentManager.MdiActiveDocument != tickDoc)
            {
                StopTick();
                tickDoc = null;
                RecordCleanup("doc-switch");
                return;
            }
            tickInTick = true;
            tickTicks++;
            try
            {
                AcadApp.Invoke(new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, tickCallback)));
            }
            catch (System.Exception ex)
            {
                tickError = ex.Message;
            }
            finally
            {
                tickInTick = false;
            }
        }

        private static void StopTick()
        {
            tickDoc = null;
            if (tickTimer == null)
            {
                tickCallback = null;
                return;
            }
            tickTimer.Stop();
            tickTimer.Tick -= TickHandler;
            tickTimer.Dispose();
            tickTimer = null;
            tickCallback = null;
        }

        private static void StopBg()
        {
            if (bgPump == null) return;
            bgPump.Stop();
            bgPump.Tick -= BgPumpTick;
            bgPump.Dispose();
            bgPump = null;
            if (Volatile.Read(ref bgActive) == 0) bgDoc = null;
        }

        private static void CloseOverlay()
        {
            frames = null;
            frameIndex = 0;
            paused = false;
            finished = false;
            if (added && anchor != null)
            {
                TransientManager.CurrentTransientManager.EraseTransient(anchor, Viewports);
                added = false;
            }
            if (registered && painter != null)
            {
                Overrule.RemoveOverrule(RXObject.GetClass(typeof(Polyline)), painter);
                registered = false;
            }
            if (painter != null)
            {
                painter.Circles.Clear();
                painter.Lines.Clear();
                painter.Texts.Clear();
                painter.Dispose();
                painter = null;
            }
            if (anchor != null)
            {
                anchor.Dispose();
                anchor = null;
            }
            if (!savedOverruling) Overrule.Overruling = false;
            overlayDoc = null;
        }

        private static void OnDocumentToBeDestroyed(object sender,
                                                    DocumentCollectionEventArgs e)
        {
            bool did = false;
            if (overlayDoc != null && e.Document == overlayDoc)
            {
                StopTimer();
                CloseOverlay();
                did = true;
            }
            if (tickDoc != null && e.Document == tickDoc)
            {
                StopTick();
                tickDoc = null;
                did = true;
            }
            if (bgDoc != null && e.Document == bgDoc)
            {
                CancelBgWork();
                bgStatus = "cancelled";
                did = true;
            }
            if (did) RecordCleanup("doc-close");
        }

        private static void OnDocumentActivated(object sender,
                                                DocumentCollectionEventArgs e)
        {
            if (overlayDoc != null && e.Document != overlayDoc &&
                (added || timer != null))
            {
                StopTimer();
                CloseOverlay();
                RecordCleanup("doc-switch");
            }
        }

        private static void StopTimer()
        {
            if (timer == null) return;
            timer.Stop();
            timer.Tick -= OnTick;
            timer.Dispose();
            timer = null;
        }

        private static string StatusText()
        {
            RefreshModalState(true);
            if (overlayDoc != null &&
                AcadApp.DocumentManager.MdiActiveDocument != overlayDoc)
            {
                StopTimer();
                CloseOverlay();
                RecordCleanup("doc-switch");
                return "inactive";
            }
            if (timer != null && timer.Enabled) return "running";
            if (paused) return "paused";
            if (finished) return "done";
            if (added) return "active";
            return "inactive";
        }

        private static void UpdateScreen()
        {
            Document doc = AcadApp.DocumentManager.MdiActiveDocument;
            if (doc != null) doc.Editor.UpdateScreen();
        }

        private static ResultBuffer Text(string value)
        {
            return new ResultBuffer(new TypedValue((int)LispDataType.Text, value));
        }
    }
}
