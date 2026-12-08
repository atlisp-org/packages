using System;
using System.Collections.Generic;
using System.Globalization;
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

    internal sealed class Painter : DrawableOverrule
    {
        private readonly Polyline anchor;
        internal readonly List<CircleSpec> Circles = new List<CircleSpec>();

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
        private static readonly IntegerCollection Viewports = new IntegerCollection();

        private static List<List<CircleSpec>> frames;
        private static int frameIndex;
        private static WinTimer timer;
        private static bool paused;
        private static bool finished;
        private static bool inTick;

        [LispFunction("at-runtime-overlay-begin")]
        public static ResultBuffer Begin(ResultBuffer args)
        {
            try
            {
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

        [LispFunction("at-runtime-overlay-end")]
        public static ResultBuffer End(ResultBuffer args)
        {
            try
            {
                StopTimer();
                frames = null;
                frameIndex = 0;
                paused = false;
                finished = false;

                if (added)
                {
                    TransientManager.CurrentTransientManager.EraseTransient(anchor, Viewports);
                    added = false;
                }
                if (registered)
                {
                    Overrule.RemoveOverrule(RXObject.GetClass(typeof(Polyline)), painter);
                    registered = false;
                }
                if (painter != null)
                {
                    painter.Circles.Clear();
                    painter.Dispose();
                    painter = null;
                }
                if (anchor != null)
                {
                    anchor.Dispose();
                    anchor = null;
                }
                if (!savedOverruling) Overrule.Overruling = false;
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
                if (frames == null || paused || finished)
                    return;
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
            return added;
        }

        private static void ApplyFrame(List<CircleSpec> circles)
        {
            if (painter == null || anchor == null || !added) return;
            painter.Circles.Clear();
            painter.Circles.AddRange(circles);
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
