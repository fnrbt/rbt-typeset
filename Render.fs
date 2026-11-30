/// PDF rendering: converts positioned boxes to FsPdf DrawOps
namespace Rbt.Typeset.Render

open Rbt.Typeset
open Rbt.Typeset.Boxes
open Rbt.Typeset.Shaping
open Rbt.Typeset.Styles
open Rbt.Typeset.Pages
open Rbt.Typeset.Drawing
open Rbt.Pdf
open Rbt.Pdf.Draw

/// Render context
type RenderContext = {
    /// Loaded fonts (name -> TrueType font)
    Fonts: Map<string, Font.TrueTypeFont>
    /// Loaded images (name -> image reference)
    Images: Map<string, string>
    /// Current fill color
    FillColor: Color.Color
    /// Current font
    CurrentFont: string option
    /// Current font size
    CurrentFontSize: float
}

module RenderContext =
    let empty = {
        Fonts = Map.empty
        Images = Map.empty
        FillColor = Color.black
        CurrentFont = None
        CurrentFontSize = 0.0
    }

    let withFonts fonts ctx = { ctx with Fonts = fonts }
    let withImages images ctx = { ctx with Images = images }

/// Rendering functions
module Render =
    /// Convert Typeset color to FsPdf color (RGB only, alpha handled separately)
    let private toFsPdfColor (color: Styles.Color) : Color.Color =
        Color.rgb color.R color.G color.B

    /// Generate DrawOps to set fill alpha if not fully opaque
    let private setFillAlpha (color: Styles.Color) : DrawOp list =
        if color.A < 1.0 then
            [DrawOp.SetFillAlpha color.A]
        else
            []

    /// Generate DrawOps to reset fill alpha to opaque
    let private resetFillAlpha (color: Styles.Color) : DrawOp list =
        if color.A < 1.0 then
            [DrawOp.SetFillAlpha 1.0]
        else
            []

    /// Render a shaped text run at a position
    let private renderTextRun (ctx: RenderContext) (run: ShapedRun) (x: float<pt>) (y: float<pt>) : DrawOp list =
        match ctx.Fonts.TryFind run.FontName with
        | Some font ->
            // Get horizontal scale (1.0 = normal, font expansion may set other values)
            let hScale = run.HorizontalScale

            // Build glyphs with kerning adjustments
            // The PDF uses base font widths, but shaper may have applied kerning
            // We need to add kern adjustments to compensate
            let glyphsWithKern =
                run.Glyphs
                |> Array.map (fun g ->
                    // Get the base width from the font
                    let baseWidthFu =
                        if g.GlyphId < font.GlyphWidths.Length then
                            font.GlyphWidths.[g.GlyphId]
                        else
                            font.GlyphWidths.[0]  // fallback to .notdef

                    // Convert base width to points (accounting for horizontal scale)
                    let baseWidthPt = float baseWidthFu / float font.UnitsPerEm * float run.FontSize * hScale

                    // Calculate kern adjustment: difference between scaled base and actual advance
                    // Positive kern = move left (decrease space), negative = move right
                    let diff = baseWidthPt - float g.Advance * hScale

                    // Convert to 1/1000 em units for TJ operator
                    let kern = int (diff / float run.FontSize * 1000.0)

                    (g.GlyphId, kern))

            // Apply horizontal scale via TextMatrix: [hScale 0 0 1 x y]
            let textMatrix =
                if abs(hScale - 1.0) < 0.001 then
                    DrawOp.TextMatrix (1.0, 0.0, 0.0, 1.0, float x, float y)
                else
                    DrawOp.TextMatrix (hScale, 0.0, 0.0, 1.0, float x, float y)

            [
                DrawOp.BeginText
                DrawOp.SetFont (run.FontName, float run.FontSize)
                textMatrix
                DrawOp.ShowTextHexWithKern glyphsWithKern
                DrawOp.EndText
            ]
        | None ->
            // Fallback to standard font with regular text
            let hScale = run.HorizontalScale
            let textMatrix =
                if abs(hScale - 1.0) < 0.001 then
                    DrawOp.TextMatrix (1.0, 0.0, 0.0, 1.0, float x, float y)
                else
                    DrawOp.TextMatrix (hScale, 0.0, 0.0, 1.0, float x, float y)
            [
                DrawOp.BeginText
                DrawOp.SetFont (run.FontName, float run.FontSize)
                textMatrix
                DrawOp.EndText
            ]

    /// Render a rule (line)
    let private fillRect color x y width height =
        Draw.fillRect color x y width height

    let private renderRule (width: float<pt>) (height: float<pt>) (x: float<pt>) (y: float<pt>) : DrawCommand list =
        [fillRect Colors.black x y width height]

    /// Render an image
    let private renderImage (_ctx: RenderContext) (name: string) (width: float<pt>) (height: float<pt>) (x: float<pt>) (y: float<pt>) : DrawCommand list =
        [Draw.image name x y width height]

    let private renderCroppedImage (_ctx: RenderContext) (name: string) (crop: ImageCrop) (width: float<pt>) (height: float<pt>) (x: float<pt>) (y: float<pt>) : DrawCommand list =
        [Draw.croppedImage name crop x y width height]

    /// Render styled text with color, background, and decorations
    let private renderStyledText (_ctx: RenderContext) (run: ShapedRun) (style: InlineStyle) (x: float<pt>) (y: float<pt>) : DrawCommand list =
        let w = run.TotalAdvance
        let h = run.Ascender
        let d = run.Descender

        // Background highlight
        let bgOps =
            match style.Background with
            | Some color ->
                [fillRect color x (y - d) w (h + d)]
            | None -> []

        // Baseline adjustment for super/subscript
        let adjustedY =
            match style.Baseline with
            | BaselineShift shift -> y + shift
            | NormalBaseline -> y

        // Text color with alpha support
        // Text rendering
        let textOps = [DrawCommand.DrawText (run, style, x, adjustedY)]

        // Decorations (underline, strikethrough)
        let decorOps =
            let underlineOps =
                match style.Decoration with
                | Underline | UnderlineStrikethrough ->
                    let lineY = style.UnderlineOffset |> Option.map ((+) y) |> Option.defaultValue (y - d - 1.0<pt>)
                    let lineThickness = style.UnderlineThickness |> Option.defaultValue (max 0.5<pt> (run.FontSize * 0.05))
                    let lineColor = style.Color |> Option.defaultValue Colors.black
                    [fillRect lineColor x lineY w lineThickness]
                | _ -> []

            let strikeOps =
                match style.Decoration with
                | Strikethrough | UnderlineStrikethrough ->
                    let lineY = style.StrikethroughOffset |> Option.map ((+) y) |> Option.defaultValue (y + h * 0.35)
                    let lineThickness = style.StrikethroughThickness |> Option.defaultValue (max 0.5<pt> (run.FontSize * 0.05))
                    let lineColor = style.Color |> Option.defaultValue Colors.black
                    [fillRect lineColor x lineY w lineThickness]
                | _ -> []

            underlineOps @ strikeOps

        bgOps @ textOps @ decorOps

    /// Render a single box at a position
    let rec renderBox (ctx: RenderContext) (box: Box) (x: float<pt>) (y: float<pt>) : DrawCommand list =
        match box with
        | Box.Content (content, w, h, d) ->
            match content with
            | Text run ->
                // Y is baseline position
                [DrawCommand.DrawText (run, InlineStyle.none, x, y)]
            | StyledText (run, style) ->
                // Render with color, background, decorations
                renderStyledText ctx run style x y
            | Rule ->
                // For rules, render at y (bottom of box), extending upward
                renderRule w h x y
            | Image name ->
                // y is already the bottom of the box (after height subtracted by VBox)
                renderImage ctx name w h x y
            | CroppedImage (name, crop) ->
                // y is already the bottom of the box (after height subtracted by VBox)
                renderCroppedImage ctx name crop w h x y
            | Drawing commands ->
                // y is the bottom of the box (depth 0); commands are box-local.
                Rbt.Typeset.Drawing.Draw.placed x y commands

        | Box.HBox (items, _, _, _) when items |> List.exists (function HItemBox (Box.Cell _) -> true | _ -> false) ->
            // Render table-row cells in phases so shared borders are resolved once per row.
            let stroke (border: BorderStyle) : Rbt.Typeset.BorderGrid.Stroke =
                { Color = border.Color
                  Width = border.Width
                  Style = Some "single"
                  Priority = 0 }

            let renderCellContent content background paddingLeft cellX =
                let w = Box.width content
                let h = Box.height content
                let bgOps = background |> Option.map (fun color -> fillRect color cellX y w h) |> Option.toList
                bgOps @ renderBox ctx content (cellX + paddingLeft) y

            let dashPattern (width: float<pt>) (style: string option) : float<pt> list =
                match Rbt.Typeset.BorderGrid.styleKey style with
                | "dotted" -> [width; width]
                | "dashed"
                | "dashsmallgap" -> [width * 3.0; width * 1.5]
                | "dotdash"
                | "dashdotstroked" -> [width * 3.0; width * 1.5; width; width * 1.5]
                | "dotdotdash" -> [width * 3.0; width * 1.5; width; width * 1.5; width; width * 1.5]
                | _ -> []

            let strokeParts (width: float<pt>) style =
                let width = max 0.25<pt> width
                Rbt.Typeset.BorderGrid.strokePattern style
                |> List.map (fun (offset, partWidth) -> offset * width, max 0.25<pt> (partWidth * width))

            let renderSegment (segment: Rbt.Typeset.BorderGrid.Segment) =
                strokeParts segment.Stroke.Width segment.Stroke.Style
                |> List.map (fun (offset, width) ->
                    let x1, y1, x2, y2 =
                        if segment.Y1 = segment.Y2 then segment.X1, segment.Y1 + offset, segment.X2, segment.Y2 + offset
                        else segment.X1 + offset, segment.Y1, segment.X2 + offset, segment.Y2
                    let style = { Rbt.Typeset.Drawing.StrokeStyle.create segment.Stroke.Color width with Dash = dashPattern width segment.Stroke.Style }
                    DrawCommand.StrokePath (style, [Rbt.Typeset.Drawing.MoveTo { X = x1; Y = y1 }; Rbt.Typeset.Drawing.LineTo { X = x2; Y = y2 }]))

            let mutable currentX = x
            let mutable contentOps = []
            let mutable cells: Rbt.Typeset.BorderGrid.Cell list = []
            for item in items do
                match item with
                | HItemBox (Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, _paddingRight, _)) ->
                    let w = Box.width content
                    let h = Box.height content
                    contentOps <- contentOps @ renderCellContent content background paddingLeft currentX
                    cells <- cells @ [{ X = currentX
                                        Y = y
                                        Width = w
                                        Height = h
                                        Edges = { Top = borderTop |> Option.map stroke
                                                  Right = borderRight |> Option.map stroke
                                                  Bottom = borderBottom |> Option.map stroke
                                                  Left = borderLeft |> Option.map stroke } }]
                    currentX <- currentX + w
                | HItemBox b ->
                    contentOps <- contentOps @ renderBox ctx b currentX y
                    currentX <- currentX + Box.width b
                | HItemGlue g ->
                    currentX <- currentX + g.Width
                | HItemPenalty _ -> ()
                | HItemDiscretionary (_, _, Some nb) ->
                    contentOps <- contentOps @ renderBox ctx nb currentX y
                    currentX <- currentX + Box.width nb
                | HItemDiscretionary _ -> ()

            let borderOps = cells |> Rbt.Typeset.BorderGrid.resolve |> List.collect renderSegment
            contentOps @ borderOps

        | Box.HBox (items, _, _, _) ->
            // Render items left to right
            let mutable currentX = x
            let mutable ops = []
            for item in items do
                match item with
                | HItemBox b ->
                    ops <- ops @ renderBox ctx b currentX y
                    currentX <- currentX + Box.width b
                | HItemGlue g ->
                    currentX <- currentX + g.Width
                | HItemPenalty _ -> ()
                | HItemDiscretionary (_, _, Some nb) ->
                    ops <- ops @ renderBox ctx nb currentX y
                    currentX <- currentX + Box.width nb
                | HItemDiscretionary _ -> ()
            ops

        | Box.VBox (items, _, h, _) ->
            // Render items top to bottom
            // y is the BOTTOM of the VBox, so start from y + h (the top)
            let mutable currentY = y + h
            let mutable ops = []
            for item in items do
                match item with
                | VItemBox b ->
                    currentY <- currentY - Box.height b
                    ops <- ops @ renderBox ctx b x currentY
                    currentY <- currentY - Box.depth b
                | VItemTableRow (row, _, _) ->
                    currentY <- currentY - Box.height row
                    ops <- ops @ renderBox ctx row x currentY
                    currentY <- currentY - Box.depth row
                | VItemGlue g ->
                    currentY <- currentY - g.Width
                | VItemPenalty _ -> ()
                | VItemMarginNote _ -> ()  // Margin notes are positioned separately by page breaker
                | VItemFloat _ -> ()  // Floats are positioned separately by page breaker
                | VItemResetPageNumber _ -> ()  // Page control items don't render
                | VItemSetPageFormat _
                | VItemSetPageGeometry _
                | VItemSetRunningContentDynamic _ -> ()
                | VItemSetRunningContent _ -> ()
                | VItemPlaced _ -> ()
                | VItemPageFootnote _ -> ()
            ops

        | Box.Kern _ ->
            []  // Kerns are just spacing, nothing to render

        | Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, _paddingRight, _) ->
            let w = Box.width content
            let h = Box.height content

            // Render background first (if any)
            let bgOps =
                match background with
                | Some color ->
                    [fillRect color x y w h]
                | None -> []

            // Render borders with alpha support
            let renderBorder (b: BorderStyle) x y width height =
                [fillRect b.Color x y width height]

            let borderOps =
                let mutable ops = []

                // Top border
                match borderTop with
                | Some b ->
                    ops <- ops @ renderBorder b x (y + h - b.Width) w b.Width
                | None -> ()

                // Bottom border
                match borderBottom with
                | Some b ->
                    ops <- ops @ renderBorder b x y w b.Width
                | None -> ()

                // Left border
                match borderLeft with
                | Some b ->
                    ops <- ops @ renderBorder b x y b.Width h
                | None -> ()

                // Right border
                match borderRight with
                | Some b ->
                    ops <- ops @ renderBorder b (x + w - b.Width) y b.Width h
                | None -> ()

                ops

            // Render content
            let contentOps = renderBox ctx content (x + paddingLeft) y

            bgOps @ borderOps @ contentOps

        | Box.Rotated (content, angleDeg) ->
            // PDF uses radians, positive angle is counterclockwise
            let angleRad = angleDeg * System.Math.PI / 180.0
            let cosA = cos angleRad
            let sinA = sin angleRad

            // Calculate content dimensions
            let contentW = Box.width content
            let contentH = Box.height content + Box.depth content

            // Calculate center of bounding box for rotation
            let boxW = Box.width box
            let boxH = Box.height box
            let centerX = x + boxW / 2.0
            let centerY = y + boxH / 2.0

            // Render with transformation:
            // 1. Save state
            // 2. Translate to rotation center
            // 3. Apply rotation matrix
            // 4. Translate back to position content
            // 5. Render content at origin
            // 6. Restore state
            [
                DrawCommand.SaveState
                // Translate to center, rotate, translate content to be centered
                DrawCommand.Transform {
                    A = cosA
                    B = sinA
                    C = -sinA
                    D = cosA
                    E = centerX - cosA * (contentW / 2.0) + sinA * (contentH / 2.0)
                    F = centerY - sinA * (contentW / 2.0) - cosA * (contentH / 2.0)
                }
            ]
            @ renderBox ctx content 0.0<pt> 0.0<pt>
            @ [DrawCommand.RestoreState]

    /// Render a positioned box
    let renderPositionedBox (ctx: RenderContext) (pbox: PositionedBox) : DrawCommand list =
        renderBox ctx pbox.Box pbox.X pbox.Y

    let private pdfContext (ctx: RenderContext) : Rbt.Typeset.Drawing.Pdf.Context = {
        Fonts = ctx.Fonts
        Images = ctx.Images
    }

    let private toPdfOps ctx commands =
        Rbt.Typeset.Drawing.Pdf.toDrawOpList (pdfContext ctx) commands

    let renderPageDrawing (ctx: RenderContext) (page: Page) (totalPages: int) : DrawCommand list =
        let template = page.Template
        let geom = template.Geometry
        let contentOps = page.Content |> List.collect (renderPositionedBox ctx)

        let headerOps =
            let header =
                if page.SectionPageNumber = 1 then template.FirstPageHeader |> Option.orElse template.Header
                elif page.SectionPageNumber % 2 = 0 then template.EvenPageHeader |> Option.orElse template.Header
                else template.Header
            match header with
            | Some h ->
                let headerBox = h.Build page.PageNumber totalPages
                let headerY = geom.Height - h.Distance - h.Height
                renderBox ctx headerBox geom.MarginLeft headerY
            | None -> []

        let footerOps =
            let footer =
                if page.SectionPageNumber = 1 then template.FirstPageFooter |> Option.orElse template.Footer
                elif page.SectionPageNumber % 2 = 0 then template.EvenPageFooter |> Option.orElse template.Footer
                else template.Footer
            match footer with
            | Some f ->
                let footerBox = f.Build page.PageNumber totalPages
                let footerY = f.Distance
                renderBox ctx footerBox geom.MarginLeft footerY
            | None -> []

        let overlays =
            if page.SectionPageNumber = 1 then template.FirstPageOverlays @ template.Overlays
            else template.Overlays

        let overlayOps =
            overlays |> List.collect (fun overlay ->
                let box = overlay.Content page.PageNumber totalPages
                let boxW = Box.width box
                let boxH = Box.height box + Box.depth box
                let (x, y) =
                    match overlay.Position with
                    | AtCorner (corner, offsetX, offsetY) ->
                        match corner with
                        | TopLeft -> (offsetX, geom.Height - offsetY - boxH)
                        | TopRight -> (geom.Width - offsetX - boxW, geom.Height - offsetY - boxH)
                        | BottomLeft -> (offsetX, offsetY)
                        | BottomRight -> (geom.Width - offsetX - boxW, offsetY)
                    | Absolute (ax, ay) -> (ax, ay)
                    | PageCenter -> ((geom.Width - boxW) / 2.0, (geom.Height - boxH) / 2.0)
                renderBox ctx box x y)

        headerOps @ contentOps @ footerOps @ overlayOps

    /// Render a page to DrawOps
    let renderPage (ctx: RenderContext) (page: Page) (totalPages: int) : DrawOp list =
        renderPageDrawing ctx page totalPages |> toPdfOps ctx

/// Render all pages and build a PDF document
module PdfBuilder =
    open Rbt.Pdf.Doc

    let private drawingContext fonts images : Rbt.Typeset.Drawing.Pdf.Context = {
        Fonts = fonts
        Images = images |> Map.map (fun name _ -> name)
    }

    let rec private materializeElementForPage pageNum totalPages element =
        let materializeSpan = function
            | Document.TextSpan.PageNumber (_, style) -> Document.TextSpan.Span (style, string pageNum)
            | Document.TextSpan.PageCount (_, style) -> Document.TextSpan.Span (style, string totalPages)
            | span -> span
        let materializeElements = List.map (materializeElementForPage pageNum totalPages)
        match element with
        | Document.Element.RichParagraph (spans, style) -> Document.Element.RichParagraph (spans |> List.map materializeSpan, style)
        | Document.Element.Table table ->
            let cell (cell: Document.TableCell) : Document.TableCell = { cell with Content = materializeElements cell.Content }
            let row (row: Document.TableRow) : Document.TableRow = { row with Cells = row.Cells |> List.map cell }
            Document.Element.Table { table with HeaderRows = table.HeaderRows |> List.map row; BodyRows = table.BodyRows |> List.map row; FooterRows = table.FooterRows |> List.map row }
        | Document.Element.BlockQuote elements -> Document.Element.BlockQuote (materializeElements elements)
        | Document.Element.Styled (style, elements) -> Document.Element.Styled (style, materializeElements elements)
        | Document.Element.Columns (config, elements) -> Document.Element.Columns (config, materializeElements elements)
        | Document.Element.Flex (config, items) -> Document.Element.Flex (config, items |> List.map (fun item -> { item with Content = materializeElementForPage pageNum totalPages item.Content }))
        | Document.Element.MarginNote (content, side) -> Document.Element.MarginNote (materializeElementForPage pageNum totalPages content, side)
        | Document.Element.Float (content, position) -> Document.Element.Float (materializeElements content, position)
        | Document.Element.Wrap (box, side, content) -> Document.Element.Wrap (materializeElementForPage pageNum totalPages box, side, materializeElements content)
        | Document.Element.Container (content, style) -> Document.Element.Container (materializeElements content, style)
        | Document.Element.SetRunningContent (target, distance, content) -> Document.Element.SetRunningContent (target, distance, materializeElements content)
        | Document.Element.PositionedBlock positioned -> Document.Element.PositionedBlock { positioned with Content = materializeElements positioned.Content }
        | Document.Element.PlacedBlock (x, y, width, height, content) -> Document.Element.PlacedBlock (x, y, width, height, materializeElements content)
        | Document.Element.PageFootnote content -> Document.Element.PageFootnote (materializeElements content)
        | other -> other

    let private runningBox ctx pageNum totalPages content =
        let items = content |> List.map (materializeElementForPage pageNum totalPages) |> List.collect (Layout.Layout.layoutElement ctx) |> Layout.Layout.inlineTableHeaders
        let height = items |> List.sumBy VItem.height
        Box.VBox (items, ctx.ContentWidth, height, 0.0<pt>)

    let private withInitialRunningContent ctx (doc: Document.Document) =
        let toRunningContent (content: Document.RunningContentDefinition) =
            let measured = runningBox ctx 1 1 content.Content
            Some {
                Height = Box.totalHeight measured
                Distance = content.Distance
                Build = fun pageNum totalPages -> runningBox ctx pageNum totalPages content.Content
            }
        let applyOne template (content: Document.RunningContentDefinition) =
            match content.Target with
            | RunningHeader -> { template with Header = toRunningContent content }
            | RunningFooter -> { template with Footer = toRunningContent content }
            | RunningFirstPageHeader -> { template with FirstPageHeader = toRunningContent content }
            | RunningFirstPageFooter -> { template with FirstPageFooter = toRunningContent content }
            | RunningEvenPageHeader -> { template with EvenPageHeader = toRunningContent content }
            | RunningEvenPageFooter -> { template with EvenPageFooter = toRunningContent content }
        (Document.Document.firstPageTemplate doc, Document.Document.firstInitialRunningContent doc) ||> List.fold applyOne

    /// Walk a list of DrawOp lists and accumulate, per font name, the set of
    /// glyph IDs referenced. We track the current font as we traverse so
    /// each ShowTextHex/ShowTextHexWithKern op gets attributed correctly.
    let private collectGlyphUsage (allOps: DrawOp list seq) : Map<string, Set<int>> =
        let usage = System.Collections.Generic.Dictionary<string, System.Collections.Generic.HashSet<int>>()
        let bumpFont name =
            if not (usage.ContainsKey name) then
                usage.[name] <- System.Collections.Generic.HashSet<int>()
        for ops in allOps do
            let mutable currentFont = ""
            for op in ops do
                match op with
                | DrawOp.SetFont (name, _) ->
                    currentFont <- name
                    bumpFont name
                | DrawOp.ShowTextHex hex when currentFont <> "" ->
                    bumpFont currentFont
                    let set = usage.[currentFont]
                    let mutable i = 0
                    while i + 4 <= hex.Length do
                        let gid = System.Convert.ToInt32(hex.Substring(i, 4), 16)
                        set.Add(gid) |> ignore
                        i <- i + 4
                | DrawOp.ShowTextHexWithKern pairs when currentFont <> "" ->
                    bumpFont currentFont
                    let set = usage.[currentFont]
                    for (gid, _kern) in pairs do
                        set.Add(gid) |> ignore
                | _ -> ()
        usage |> Seq.map (fun kv -> kv.Key, Set.ofSeq kv.Value) |> Map.ofSeq

    /// Build a complete PDF from already-rendered drawing pages. Fonts are
    /// subsetted to only the glyphs actually referenced after PDF lowering.
    let buildPdfWithImagesFromDrawingPages (fonts: Map<string, Font.TrueTypeFont>) (images: Map<string, ImageInfo>) (drawingPages: (PageGeometry * Rbt.Typeset.Drawing.DrawCommand list) list) : byte[] =
        let builder = create ()
        let drawingCtx = drawingContext fonts images

        let renderedPages =
            drawingPages
            |> List.map (fun (geom, commands) ->
                geom, Rbt.Typeset.Drawing.Pdf.toDrawOpList drawingCtx commands)

        let usage = collectGlyphUsage (renderedPages |> List.map snd)

        let mutable remaps : Map<string, Map<int, int>> = Map.empty
        let usedFontNames =
            fonts
            |> Map.toList
            |> List.choose (fun (name, font) ->
                match Map.tryFind name usage with
                | Some gids when not (Set.isEmpty gids) ->
                    let remap = loadFontBytesSubset builder name font.Data gids
                    remaps <- remaps |> Map.add name remap
                    Some name
                | _ -> None)

        let remapHex (remap: Map<int, int>) (hex: string) : string =
            let sb = System.Text.StringBuilder(hex.Length)
            let mutable i = 0
            while i + 4 <= hex.Length do
                let oldGid = System.Convert.ToInt32(hex.Substring(i, 4), 16)
                let newGid = Map.tryFind oldGid remap |> Option.defaultValue 0
                sb.AppendFormat("{0:X4}", newGid) |> ignore
                i <- i + 4
            sb.ToString()

        let remapOps (ops: DrawOp list) : DrawOp list =
            let mutable currentRemap : Map<int, int> = Map.empty
            ops
            |> List.map (fun op ->
                match op with
                | DrawOp.SetFont (name, _) ->
                    currentRemap <- Map.tryFind name remaps |> Option.defaultValue Map.empty
                    op
                | DrawOp.ShowTextHex hex when not (Map.isEmpty currentRemap) ->
                    DrawOp.ShowTextHex (remapHex currentRemap hex)
                | DrawOp.ShowTextHexWithKern pairs when not (Map.isEmpty currentRemap) ->
                    let remapped =
                        pairs
                        |> Array.map (fun (gid, kern) ->
                            let newGid = Map.tryFind gid currentRemap |> Option.defaultValue 0
                            newGid, kern)
                    DrawOp.ShowTextHexWithKern remapped
                | _ -> op)

        let remappedPages =
            renderedPages |> List.map (fun (geom, ops) -> geom, remapOps ops)

        for KeyValue(name, imgInfo) in images do
            match imgInfo.Format with
            | Jpeg ->
                match addJpeg builder name imgInfo.Data with
                | Ok _ -> ()
                | Error error -> invalidOp (sprintf "Invalid JPEG image '%s': %s" name error)
            | Png ->
                match addPng builder name imgInfo.Data with
                | Ok _ -> ()
                | Error error -> invalidOp (sprintf "Invalid PNG image '%s': %s" name error)
            | RgbFlate ->
                let pdfInfo: Rbt.Pdf.Image.ImageInfo = {
                    Width = imgInfo.PixelWidth
                    Height = imgInfo.PixelHeight
                    ColorSpace = "DeviceRGB"
                    BitsPerComponent = 8
                    Data = imgInfo.Data
                    Filter = Some "FlateDecode"
                }
                let imgRef = Rbt.Pdf.Image.toXObject builder.Doc pdfInfo
                builder.Images <- Map.add name imgRef builder.Images

        let imageNames = images |> Map.keys |> List.ofSeq
        for (geom, ops) in remappedPages do
            addPage builder (float geom.Width, float geom.Height) usedFontNames imageNames ops
            |> ignore

        toBytes builder

    /// Build a complete PDF from pages with ImageInfo. Fonts are subsetted
    /// to only the glyphs actually referenced in the rendered ops (plus the
    /// `.notdef` glyph and composite-glyph closure).
    let buildPdfWithImages (fonts: Map<string, Font.TrueTypeFont>) (images: Map<string, ImageInfo>) (pages: Page list) : byte[] =
        let ctx = {
            Fonts = fonts
            Images = images |> Map.map (fun name _ -> name)
            FillColor = Color.black
            CurrentFont = None
            CurrentFontSize = 0.0
        }
        let totalPages = List.length pages
        let drawingPages =
            pages
            |> List.map (fun page ->
                let geom = page.Template.Geometry
                let commands = Render.renderPageDrawing ctx page totalPages
                geom, commands)
        buildPdfWithImagesFromDrawingPages fonts images drawingPages

    /// Build a complete PDF from pages (legacy, byte[] images)
    let buildPdf (fonts: Map<string, Font.TrueTypeFont>) (images: Map<string, byte[]>) (pages: Page list) : byte[] =
        // Convert byte[] to ImageInfo
        let imageInfos =
            images
            |> Map.toSeq
            |> Seq.choose (fun (name, data) ->
                ImageInfo.fromBytes data
                |> Option.map (fun info -> (name, info)))
            |> Map.ofSeq
        buildPdfWithImages fonts imageInfos pages

    /// Build PDF from a document with optional hyphenation and hanging punctuation
    let buildFromDocumentWithOptions (shaper: IShaper) (hyphenate: Boxes.TextToItems.HyphenationFn option) (hangingPunct: Breaking.BuildLines.HangingPunctuationConfig) (doc: Document.Document) (fonts: Map<string, Font.TrueTypeFont>) : byte[] =
        // Layout document with options
        let ctx =
            Layout.LayoutContext.create shaper doc
            |> Layout.LayoutContext.withHangingPunctuation hangingPunct
        let ctx =
            match hyphenate with
            | Some h -> Layout.LayoutContext.withHyphenation h ctx
            | None -> ctx

        let vitems = Layout.Layout.layoutSectionedDocumentWithContext doc ctx

        // Break into pages
        let pageParams = {
            PageBreakParams.defaults with
                Template = withInitialRunningContent ctx doc
        }
        let pages = PageBreaker.breakPages pageParams vitems

        // Render to PDF
        buildPdf fonts Map.empty pages

    /// Build PDF from a document with images that have intrinsic dimensions
    let buildFromDocumentWithOptionsAndImages (shaper: IShaper) (hyphenate: Boxes.TextToItems.HyphenationFn option) (hangingPunct: Breaking.BuildLines.HangingPunctuationConfig) (doc: Document.Document) (fonts: Map<string, Font.TrueTypeFont>) (images: Map<string, ImageInfo>) : byte[] =
        // Layout document with options and images
        let ctx =
            Layout.LayoutContext.create shaper doc
            |> Layout.LayoutContext.withHangingPunctuation hangingPunct
            |> Layout.LayoutContext.withImages images
        let ctx =
            match hyphenate with
            | Some h -> Layout.LayoutContext.withHyphenation h ctx
            | None -> ctx

        let vitems = Layout.Layout.layoutSectionedDocumentWithContext doc ctx

        // Break into pages
        let pageParams = {
            PageBreakParams.defaults with
                Template = withInitialRunningContent ctx doc
        }
        let pages = PageBreaker.breakPages pageParams vitems

        // Render to PDF with images
        buildPdfWithImages fonts images pages

    /// Build PDF from a document with optional hyphenation
    let buildFromDocumentWithHyphenation (shaper: IShaper) (hyphenate: Boxes.TextToItems.HyphenationFn option) (doc: Document.Document) (fonts: Map<string, Font.TrueTypeFont>) : byte[] =
        buildFromDocumentWithOptions shaper hyphenate Breaking.BuildLines.HangingPunctuationConfig.disabled doc fonts

    /// Build PDF from a document and shaper (no hyphenation)
    let buildFromDocument (shaper: IShaper) (doc: Document.Document) (fonts: Map<string, Font.TrueTypeFont>) : byte[] =
        buildFromDocumentWithHyphenation shaper None doc fonts
