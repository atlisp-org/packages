using System;
using System.Collections.Generic;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.GraphicsInterface;
using Autodesk.AutoCAD.Runtime;
using AcadApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using Polyline = Autodesk.AutoCAD.DatabaseServices.Polyline;

namespace AtEvac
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

        [LispFunction("at-evac-overlay-begin")]
        public static ResultBuffer Begin(ResultBuffer args)
        {
            try
            {
                if (anchor == null)
                {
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
                }
                return Text(added ? "ok" : "rejected");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-evac-overlay-frame")]
        public static ResultBuffer Frame(ResultBuffer args)
        {
            try
            {
                if (painter == null || anchor == null || !added)
                    return Text("not-started");

                List<double> values = new List<double>();
                foreach (TypedValue tv in args)
                {
                    object v = tv.Value;
                    if (v is double) values.Add((double)v);
                    else if (v is int) values.Add((int)v);
                    else if (v is short) values.Add((short)v);
                    else if (v is long) values.Add((long)v);
                }

                painter.Circles.Clear();
                for (int i = 0; i + 3 < values.Count; i += 4)
                {
                    painter.Circles.Add(new CircleSpec(
                        values[i], values[i + 1], values[i + 2],
                        (short)Math.Round(values[i + 3])));
                }

                TransientManager.CurrentTransientManager.UpdateTransient(anchor, Viewports);
                Document doc = AcadApp.DocumentManager.MdiActiveDocument;
                if (doc != null) doc.Editor.UpdateScreen();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-evac-overlay-end")]
        public static ResultBuffer End(ResultBuffer args)
        {
            try
            {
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
                Document doc = AcadApp.DocumentManager.MdiActiveDocument;
                if (doc != null) doc.Editor.UpdateScreen();
                return Text("ok");
            }
            catch (System.Exception ex)
            {
                return Text("error: " + ex.Message);
            }
        }

        [LispFunction("at-evac-overlay-status")]
        public static ResultBuffer Status(ResultBuffer args)
        {
            return Text(added ? "active" : "inactive");
        }

        private static ResultBuffer Text(string value)
        {
            return new ResultBuffer(new TypedValue((int)LispDataType.Text, value));
        }
    }
}
