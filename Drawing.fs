/// Backend-neutral vector drawing commands for print/render backends.
namespace Rbt.Typeset.Drawing

open Rbt.Typeset
open Rbt.Typeset.Boxes
open Rbt.Typeset.Shaping

module Pdf =
    open Rbt.Pdf
    open Rbt.Pdf.Draw

    type Context = {
        Fonts: Map<string, Font.TrueTypeFont>
        Images: Map<string, string>
    }

    let private toFsPdfColor (color: Rbt.Typeset.Color) : Rbt.Pdf.Color.Color =
        Rbt.Pdf.Color.rgb color.R color.G color.B

    let private fillAlpha (color: Rbt.Typeset.Color) =
        if color.A < 1.0 then [DrawOp.SetFillAlpha color.A] else []

    let private strokeAlpha (color: Rbt.Typeset.Color) =
        if color.A < 1.0 then [DrawOp.SetStrokeAlpha color.A] else []

    let private resetFillAlpha (color: Rbt.Typeset.Color) =
        if color.A < 1.0 then [DrawOp.SetFillAlpha 1.0] else []

    let private resetStrokeAlpha (color: Rbt.Typeset.Color) =
        if color.A < 1.0 then [DrawOp.SetStrokeAlpha 1.0] else []

    let private lineCap = function
        | Butt -> 0
        | Round -> 1
        | Square -> 2

    let private lineJoin = function
        | Miter -> 0
        | RoundJoin -> 1
        | Bevel -> 2

    let private strokeStyleOps (style: StrokeStyle) =
        strokeAlpha style.Color @ [
            DrawOp.SetStrokeColor (toFsPdfColor style.Color)
            DrawOp.SetLineWidth (float style.Width)
            DrawOp.SetLineCap (lineCap style.Cap)
            DrawOp.SetLineJoin (lineJoin style.Join)
            DrawOp.SetMiterLimit style.MiterLimit
            DrawOp.SetDash (style.Dash |> List.map float, float style.DashOffset)
        ]

    let private resetStrokeStyleOps (style: StrokeStyle) =
        resetStrokeAlpha style.Color @ [DrawOp.SetDash ([], 0.0)]

    let private pathOps (path: PathSegment list) =
        path
        |> List.map (function
            | PathSegment.MoveTo p -> DrawOp.MoveTo (float p.X, float p.Y)
            | PathSegment.LineTo p -> DrawOp.LineTo (float p.X, float p.Y)
            | PathSegment.CubicTo (c1, c2, p) -> DrawOp.CurveTo (float c1.X, float c1.Y, float c2.X, float c2.Y, float p.X, float p.Y)
            | PathSegment.ClosePath -> DrawOp.ClosePath)

    let private renderTextRun (ctx: Context) (run: ShapedRun) (x: float<pt>) (y: float<pt>) : DrawOp list =
        match ctx.Fonts.TryFind run.FontName with
        | Some font ->
            let hScale = run.HorizontalScale
            let glyphsWithKern =
                run.Glyphs
                |> Array.map (fun g ->
                    let baseWidthFu =
                        if g.GlyphId < font.GlyphWidths.Length then font.GlyphWidths.[g.GlyphId]
                        else font.GlyphWidths.[0]
                    let baseWidthPt = float baseWidthFu / float font.UnitsPerEm * float run.FontSize * hScale
                    let diff = baseWidthPt - float g.Advance * hScale
                    let kern = int (diff / float run.FontSize * 1000.0)
                    (g.GlyphId, kern))
            let textMatrix =
                if abs(hScale - 1.0) < 0.001 then DrawOp.TextMatrix (1.0, 0.0, 0.0, 1.0, float x, float y)
                else DrawOp.TextMatrix (hScale, 0.0, 0.0, 1.0, float x, float y)
            [
                DrawOp.BeginText
                DrawOp.SetFont (run.FontName, float run.FontSize)
                textMatrix
                DrawOp.ShowTextHexWithKern glyphsWithKern
                DrawOp.EndText
            ]
        | None ->
            let hScale = run.HorizontalScale
            let textMatrix =
                if abs(hScale - 1.0) < 0.001 then DrawOp.TextMatrix (1.0, 0.0, 0.0, 1.0, float x, float y)
                else DrawOp.TextMatrix (hScale, 0.0, 0.0, 1.0, float x, float y)
            [
                DrawOp.BeginText
                DrawOp.SetFont (run.FontName, float run.FontSize)
                textMatrix
                DrawOp.EndText
            ]

    let private textOps ctx run (style: InlineStyle) x y =
        match style.Color with
        | Some color ->
            fillAlpha color @ [DrawOp.SetFillColor (toFsPdfColor color)] @ renderTextRun ctx run x y @ resetFillAlpha color @ [DrawOp.SetFillColor Rbt.Pdf.Color.black]
        | None -> renderTextRun ctx run x y

    let toDrawOps (ctx: Context) (command: DrawCommand) : DrawOp list =
        match command with
        | DrawCommand.DrawText (run, style, x, y) -> textOps ctx run style x y
        | DrawCommand.DrawLabel label -> invalidOp (sprintf "Drawing label '%s' was not shaped; labels are resolved during layout." label.Text)
        | DrawCommand.FillRect (color, rect) ->
            fillAlpha color @ [
                DrawOp.SetFillColor (toFsPdfColor color)
                DrawOp.Rect (float rect.X, float rect.Y, float rect.Width, float rect.Height)
                DrawOp.Fill
            ] @ resetFillAlpha color @ [DrawOp.SetFillColor Rbt.Pdf.Color.black]
        | DrawCommand.StrokeRect (style, rect) ->
            strokeStyleOps style @ [
                DrawOp.Rect (float rect.X, float rect.Y, float rect.Width, float rect.Height)
                DrawOp.Stroke
            ] @ resetStrokeStyleOps style
        | DrawCommand.FillPath (color, fillRule, path) ->
            fillAlpha color @ [DrawOp.SetFillColor (toFsPdfColor color)] @ pathOps path @ [
                match fillRule with
                | NonZero -> DrawOp.Fill
                | EvenOdd -> DrawOp.FillEvenOdd
            ] @ resetFillAlpha color @ [DrawOp.SetFillColor Rbt.Pdf.Color.black]
        | DrawCommand.StrokePath (style, path) ->
            strokeStyleOps style @ pathOps path @ [DrawOp.Stroke] @ resetStrokeStyleOps style
        | DrawCommand.DrawImage (name, rect) ->
            match ctx.Images.TryFind name with
            | Some imgRef ->
                [
                    DrawOp.SaveState
                    DrawOp.Transform (float rect.Width, 0.0, 0.0, float rect.Height, float rect.X, float rect.Y)
                    DrawOp.DrawXObject imgRef
                    DrawOp.RestoreState
                ]
            | None ->
                let style = StrokeStyle.create (Colors.gray 0.5) 1.0<pt>
                strokeStyleOps style @ [
                    DrawOp.Rect (float rect.X, float rect.Y, float rect.Width, float rect.Height)
                    DrawOp.Stroke
                ] @ resetStrokeStyleOps style
        | DrawCommand.DrawCroppedImage (name, crop, rect) ->
            match ctx.Images.TryFind name with
            | Some imgRef when not (ImageCrop.isEmpty crop) && crop.Left + crop.Right < 0.999 && crop.Top + crop.Bottom < 0.999 ->
                let visibleWidth = 1.0 - crop.Left - crop.Right
                let visibleHeight = 1.0 - crop.Top - crop.Bottom
                let expandedWidth = float rect.Width / visibleWidth
                let expandedHeight = float rect.Height / visibleHeight
                let expandedX = float rect.X - expandedWidth * crop.Left
                let expandedY = float rect.Y - expandedHeight * crop.Bottom
                [
                    DrawOp.SaveState
                    DrawOp.Rect (float rect.X, float rect.Y, float rect.Width, float rect.Height)
                    DrawOp.ClipPath
                    DrawOp.EndPath
                    DrawOp.Transform (expandedWidth, 0.0, 0.0, expandedHeight, expandedX, expandedY)
                    DrawOp.DrawXObject imgRef
                    DrawOp.RestoreState
                ]
            | Some imgRef ->
                [
                    DrawOp.SaveState
                    DrawOp.Transform (float rect.Width, 0.0, 0.0, float rect.Height, float rect.X, float rect.Y)
                    DrawOp.DrawXObject imgRef
                    DrawOp.RestoreState
                ]
            | None ->
                let style = StrokeStyle.create (Colors.gray 0.5) 1.0<pt>
                strokeStyleOps style @ [
                    DrawOp.Rect (float rect.X, float rect.Y, float rect.Width, float rect.Height)
                    DrawOp.Stroke
                ] @ resetStrokeStyleOps style
        | DrawCommand.SaveState -> [DrawOp.SaveState]
        | DrawCommand.RestoreState -> [DrawOp.RestoreState]
        | DrawCommand.Transform t -> [DrawOp.Transform (t.A, t.B, t.C, t.D, float t.E, float t.F)]

    let toDrawOpList ctx commands =
        commands |> List.collect (toDrawOps ctx)
