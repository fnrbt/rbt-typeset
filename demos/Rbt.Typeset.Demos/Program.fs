open System
open System.IO
open Rbt.Typeset
open Rbt.Typeset.Document
open Rbt.Typeset.Styles
open Rbt.Typeset.Drawing
open Rbt.Typeset.Drawing.Draw

let rec findRepoRoot dir =
    if Directory.Exists(Path.Combine(dir, "Fonts")) && File.Exists(Path.Combine(dir, "Rbt.Typeset.fsproj")) then dir
    else
        let parent = Directory.GetParent(dir)
        if isNull parent then failwith "Could not find typeset repository root"
        findRepoRoot parent.FullName

let repoRoot = findRepoRoot AppContext.BaseDirectory
let outputDir = Path.Combine(repoRoot, "demos/output")
Directory.CreateDirectory(outputDir) |> ignore

let fontBytes name = File.ReadAllBytes(Path.Combine(repoRoot, "Fonts", name))

let config = {
    Rbt.Typeset.Typeset.defaultConfig with
        Fonts = Map.ofList [
            "Helvetica", Rbt.Typeset.Typeset.FontBytes (fontBytes "Inter-Regular.ttf")
            "Helvetica-Bold", Rbt.Typeset.Typeset.FontBytes (fontBytes "Inter-Bold.ttf")
            "Helvetica-Italic", Rbt.Typeset.Typeset.FontBytes (fontBytes "Inter-Italic.ttf")
            "Helvetica-BoldItalic", Rbt.Typeset.Typeset.FontBytes (fontBytes "Inter-BoldItalic.ttf")
        ]
}

let border color width = { Color = color; Width = width }

let tableDemo () =
    let red = Colors.hex 0xC00000
    let blue = Colors.hex 0x2563EB
    let green = Colors.hex 0x16A34A
    let gold = Colors.hex 0xFBBF24
    let paleBlue = Colors.hex 0xDBEAFE
    let paleGreen = Colors.hex 0xDCFCE7

    let headerStyle = {
        DefaultStyles.defaults.TableHeader with
            BackgroundColor = Some (Colors.hex 0x111827)
            BorderTop = Some (border red 2.0<pt>)
            BorderRight = Some (border red 2.0<pt>)
            BorderBottom = Some (border red 2.0<pt>)
            BorderLeft = Some (border red 2.0<pt>)
            PaddingTop = 8.0<pt>
            PaddingBottom = 8.0<pt>
            PaddingLeft = 8.0<pt>
            PaddingRight = 8.0<pt>
    }

    let bodyStyle bg borderColor = {
        DefaultStyles.defaults.TableCell with
            BackgroundColor = Some bg
            BorderTop = Some (border borderColor 1.5<pt>)
            BorderRight = Some (border borderColor 1.5<pt>)
            BorderBottom = Some (border borderColor 1.5<pt>)
            BorderLeft = Some (border borderColor 1.5<pt>)
            PaddingTop = 7.0<pt>
            PaddingBottom = 7.0<pt>
            PaddingLeft = 8.0<pt>
            PaddingRight = 8.0<pt>
    }

    let cell style text = Table.styledCell style [Elements.paragraph text]
    let header text = cell headerStyle text
    let table =
        Table.create
            [ Table.column (Dim.pct 28.0) Breaking.RaggedRight
              Table.column (Dim.pct 24.0) Breaking.RaggedRight
              Table.column (Dim.pct 24.0) Breaking.RaggedRight
              Table.column (Dim.pct 24.0) Breaking.RaggedRight ]
            [ Table.row [ header "Feature"; header "Solid"; header "Colored"; header "PDF lowered" ] ]
            [ Table.row [ cell (bodyStyle paleBlue blue) "Cell background"; cell (bodyStyle paleGreen green) "Yes"; cell (bodyStyle paleBlue blue) "Yes"; cell (bodyStyle paleGreen green) "Drawing IR" ]
              Table.row [ cell (bodyStyle paleGreen green) "Cell border"; cell (bodyStyle paleBlue blue) "1.5 pt"; cell (bodyStyle (Colors.hex 0xFEF3C7) gold) "Gold"; cell (bodyStyle paleBlue blue) "PDF backend" ]
              Table.row [ cell (bodyStyle paleBlue blue) "Header border"; cell (bodyStyle paleGreen green) "2 pt"; cell (bodyStyle (Colors.hex 0xFEE2E2) red) "Red"; cell (bodyStyle paleGreen green) "Shared commands" ] ]

    let noteStyle =
        ContainerStyle.empty
        |> ContainerStyle.withBackground (Colors.hex 0xF8FAFC)
        |> ContainerStyle.withBorder (border (Colors.hex 0x334155) 1.0<pt>)
        |> ContainerStyle.withPadding (Padding.symmetric 10.0<pt> 12.0<pt>)

    let elements =
        [ Elements.h1 "Typeset styled table demo"
          Elements.paragraph "This document uses the high-level Typeset document DSL. Styled table cells are layout objects; the renderer lowers their backgrounds and borders through the backend-neutral drawing layer before producing PDF operations."
          Elements.space 8.0 ]
        @ [table]
        @ [Elements.space 12.0]
        @ [Container ([Elements.paragraph "Container borders and backgrounds use the same lower-level drawing path as table cell decoration."], noteStyle)]

    let doc = {
        Document.empty with
            Title = Some "Typeset styled table demo"
            Author = Some "Rbt.Typeset.Demos"
            Elements = elements
    }

    let bytes = Rbt.Typeset.Typeset.render config doc
    File.WriteAllBytes(Path.Combine(outputDir, "styled-table-demo.pdf"), bytes)

let drawingDemo () =
    let ctx : Rbt.Typeset.Drawing.Pdf.Context = {
        Fonts = Map.empty
        Images = Map.empty
    }

    let red = Colors.hex 0xDC2626
    let blue = Colors.hex 0x2563EB
    let green = Colors.hex 0x16A34A
    let violet = Colors.hex 0x7C3AED
    let orange = Colors.hex 0xF97316

    let solidBlue = StrokeStyle.create blue 2.0<pt>
    let dashedRed = { StrokeStyle.create red 3.0<pt> with Dash = [8.0<pt>; 4.0<pt>]; Cap = Round; Join = RoundJoin }
    let hairlineGreen = StrokeStyle.create green 1.0<pt>

    let triangle = [
        PathSegment.MoveTo (point 110.0<pt> 430.0<pt>)
        PathSegment.LineTo (point 190.0<pt> 560.0<pt>)
        PathSegment.LineTo (point 270.0<pt> 430.0<pt>)
        PathSegment.ClosePath
    ]

    let curve = [
        PathSegment.MoveTo (point 330.0<pt> 450.0<pt>)
        PathSegment.CubicTo (point 370.0<pt> 590.0<pt>, point 480.0<pt> 350.0<pt>, point 530.0<pt> 500.0<pt>)
    ]

    let commands = [
        fillRect (Colors.hex 0xF8FAFC) 72.0<pt> 88.0<pt> 451.0<pt> 660.0<pt>
        StrokeRect (solidBlue, rect 72.0<pt> 88.0<pt> 451.0<pt> 660.0<pt>)
        fillRect (Colors.withAlpha 0.18 orange) 105.0<pt> 620.0<pt> 150.0<pt> 55.0<pt>
        StrokeRect (dashedRed, rect 105.0<pt> 620.0<pt> 150.0<pt> 55.0<pt>)
        fillRect (Colors.withAlpha 0.20 green) 300.0<pt> 620.0<pt> 175.0<pt> 55.0<pt>
        StrokeRect (hairlineGreen, rect 300.0<pt> 620.0<pt> 175.0<pt> 55.0<pt>)
        FillPath (Colors.withAlpha 0.30 violet, NonZero, triangle)
        StrokePath ({ dashedRed with Dash = [12.0<pt>; 5.0<pt>; 2.0<pt>; 5.0<pt>] }, triangle)
        StrokePath ({ solidBlue with Width = 4.0<pt>; Cap = Round }, curve)
        SaveState
        Transform { A = 0.866; B = 0.5; C = -0.5; D = 0.866; E = 390.0<pt>; F = 230.0<pt> }
        fillRect (Colors.withAlpha 0.35 blue) 0.0<pt> 0.0<pt> 125.0<pt> 70.0<pt>
        StrokeRect (StrokeStyle.create violet 2.0<pt>, rect 0.0<pt> 0.0<pt> 125.0<pt> 70.0<pt>)
        RestoreState
    ]

    let ops = Rbt.Typeset.Drawing.Pdf.toDrawOpList ctx commands
    let builder = Rbt.Pdf.Doc.create ()
    Rbt.Pdf.Doc.addPage builder (595.0, 842.0) [] [] ops |> ignore
    File.WriteAllBytes(Path.Combine(outputDir, "drawing-primitives-demo.pdf"), Rbt.Pdf.Doc.toBytes builder)

tableDemo ()
drawingDemo ()

printfn "Wrote demo PDFs to %s" outputDir
