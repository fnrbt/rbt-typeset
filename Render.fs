/// PDF rendering: converts positioned boxes to FsPdf DrawOps
namespace Typeset.Render

open Typeset
open Typeset.Boxes
open Typeset.Shaping
open Typeset.Styles
open Typeset.Pages
open FsPdf
open FsPdf.Draw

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
    let private renderRule (width: float<pt>) (height: float<pt>) (x: float<pt>) (y: float<pt>) : DrawOp list =
        [
            DrawOp.Rect (float x, float y, float width, float height)
            DrawOp.Fill
        ]

    /// Render an image
    let private renderImage (ctx: RenderContext) (name: string) (width: float<pt>) (height: float<pt>) (x: float<pt>) (y: float<pt>) : DrawOp list =
        match ctx.Images.TryFind name with
        | Some imgRef ->
            [
                DrawOp.SaveState
                DrawOp.Transform (float width, 0.0, 0.0, float height, float x, float y)
                DrawOp.DrawXObject imgRef
                DrawOp.RestoreState
            ]
        | None ->
            // Render placeholder
            [
                DrawOp.SetStrokeColor (Color.gray 0.5)
                DrawOp.Rect (float x, float y, float width, float height)
                DrawOp.Stroke
            ]

    /// Render styled text with color, background, and decorations
    let private renderStyledText (ctx: RenderContext) (run: ShapedRun) (style: InlineStyle) (x: float<pt>) (y: float<pt>) : DrawOp list =
        let w = run.TotalAdvance
        let h = run.Ascender
        let d = run.Descender

        // Background highlight
        let bgOps =
            match style.Background with
            | Some color ->
                let alphaOps = setFillAlpha color
                let resetAlphaOps = resetFillAlpha color
                alphaOps @
                [
                    DrawOp.SetFillColor (toFsPdfColor color)
                    DrawOp.Rect (float x, float (y - d), float w, float (h + d))
                    DrawOp.Fill
                ] @ resetAlphaOps
            | None -> []

        // Baseline adjustment for super/subscript
        let adjustedY =
            match style.Baseline with
            | SuperscriptBaseline -> y + run.FontSize * 0.35  // Shift up
            | SubscriptBaseline -> y - run.FontSize * 0.15   // Shift down
            | NormalBaseline -> y

        // Text color with alpha support
        let setColor =
            match style.Color with
            | Some color ->
                setFillAlpha color @ [DrawOp.SetFillColor (toFsPdfColor color)]
            | None -> []

        // Reset color and alpha
        let resetColor =
            match style.Color with
            | Some color ->
                resetFillAlpha color @ [DrawOp.SetFillColor Color.black]
            | None -> []

        // Text rendering
        let textOps = renderTextRun ctx run x adjustedY

        // Decorations (underline, strikethrough)
        let decorOps =
            let underlineOps =
                match style.Decoration with
                | Underline | UnderlineStrikethrough ->
                    let lineY = y - d - 1.0<pt>  // Below descender
                    let lineThickness = max 0.5<pt> (run.FontSize * 0.05)
                    let lineColor = style.Color |> Option.defaultValue Colors.black
                    setFillAlpha lineColor @
                    [
                        DrawOp.SetFillColor (toFsPdfColor lineColor)
                        DrawOp.Rect (float x, float lineY, float w, float lineThickness)
                        DrawOp.Fill
                    ] @ resetFillAlpha lineColor
                | _ -> []

            let strikeOps =
                match style.Decoration with
                | Strikethrough | UnderlineStrikethrough ->
                    let lineY = y + h * 0.35  // Middle of x-height
                    let lineThickness = max 0.5<pt> (run.FontSize * 0.05)
                    let lineColor = style.Color |> Option.defaultValue Colors.black
                    setFillAlpha lineColor @
                    [
                        DrawOp.SetFillColor (toFsPdfColor lineColor)
                        DrawOp.Rect (float x, float lineY, float w, float lineThickness)
                        DrawOp.Fill
                    ] @ resetFillAlpha lineColor
                | _ -> []

            underlineOps @ strikeOps

        bgOps @ setColor @ textOps @ resetColor @ decorOps

    /// Render a single box at a position
    let rec renderBox (ctx: RenderContext) (box: Box) (x: float<pt>) (y: float<pt>) : DrawOp list =
        match box with
        | Box.Content (content, w, h, d) ->
            match content with
            | Text run ->
                // Y is baseline position
                renderTextRun ctx run x y
            | StyledText (run, style) ->
                // Render with color, background, decorations
                renderStyledText ctx run style x y
            | Rule ->
                // For rules, render at y (bottom of box), extending upward
                renderRule w h x y
            | Image name ->
                // y is already the bottom of the box (after height subtracted by VBox)
                renderImage ctx name w h x y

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
                | VItemTableRow (row, _) ->
                    currentY <- currentY - Box.height row
                    ops <- ops @ renderBox ctx row x currentY
                    currentY <- currentY - Box.depth row
                | VItemGlue g ->
                    currentY <- currentY - g.Width
                | VItemPenalty _ -> ()
                | VItemMarginNote _ -> ()  // Margin notes are positioned separately by page breaker
                | VItemFloat _ -> ()  // Floats are positioned separately by page breaker
                | VItemResetPageNumber _ -> ()  // Page control items don't render
                | VItemSetPageFormat _ -> ()
            ops

        | Box.Kern _ ->
            []  // Kerns are just spacing, nothing to render

        | Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, _paddingRight) ->
            let w = Box.width content
            let h = Box.height content

            // Render background first (if any)
            let bgOps =
                match background with
                | Some color ->
                    setFillAlpha color @
                    [
                        DrawOp.SetFillColor (toFsPdfColor color)
                        DrawOp.Rect (float x, float y, float w, float h)
                        DrawOp.Fill
                    ] @ resetFillAlpha color @
                    [DrawOp.SetFillColor Color.black]  // Reset to black
                | None -> []

            // Render borders with alpha support
            let renderBorder (b: BorderStyle) rect =
                setFillAlpha b.Color @
                [
                    DrawOp.SetFillColor (toFsPdfColor b.Color)
                    DrawOp.Rect rect
                    DrawOp.Fill
                ] @ resetFillAlpha b.Color

            let borderOps =
                let mutable ops = []

                // Top border
                match borderTop with
                | Some b ->
                    ops <- ops @ renderBorder b (float x, float (y + h - b.Width), float w, float b.Width)
                | None -> ()

                // Bottom border
                match borderBottom with
                | Some b ->
                    ops <- ops @ renderBorder b (float x, float y, float w, float b.Width)
                | None -> ()

                // Left border
                match borderLeft with
                | Some b ->
                    ops <- ops @ renderBorder b (float x, float y, float b.Width, float h)
                | None -> ()

                // Right border
                match borderRight with
                | Some b ->
                    ops <- ops @ renderBorder b (float (x + w - b.Width), float y, float b.Width, float h)
                | None -> ()

                if not ops.IsEmpty then
                    ops @ [DrawOp.SetFillColor Color.black]  // Reset to black
                else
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
                DrawOp.SaveState
                // Translate to center, rotate, translate content to be centered
                DrawOp.Transform (
                    cosA, sinA, -sinA, cosA,
                    float centerX - cosA * float (contentW / 2.0) + sinA * float (contentH / 2.0),
                    float centerY - sinA * float (contentW / 2.0) - cosA * float (contentH / 2.0)
                )
            ]
            @ renderBox ctx content 0.0<pt> 0.0<pt>
            @ [DrawOp.RestoreState]

    /// Render a positioned box
    let renderPositionedBox (ctx: RenderContext) (pbox: PositionedBox) : DrawOp list =
        renderBox ctx pbox.Box pbox.X pbox.Y

    /// Render a page to DrawOps
    let renderPage (ctx: RenderContext) (page: Page) (totalPages: int) : DrawOp list =
        let template = page.Template
        let geom = template.Geometry
        let contentWidth = PageSize.contentWidth geom

        // Render main content
        let contentOps = page.Content |> List.collect (renderPositionedBox ctx)

        // Render header if present
        let headerOps =
            let header =
                if page.PageNumber = 1 then
                    template.FirstPageHeader |> Option.orElse template.Header
                else
                    template.Header
            match header with
            | Some h ->
                let headerBox = h.Build page.PageNumber totalPages
                let headerY = geom.Height - geom.MarginTop + 12.0<pt> // Above content area
                renderBox ctx headerBox geom.MarginLeft headerY
            | None -> []

        // Render footer if present
        let footerOps =
            let footer =
                if page.PageNumber = 1 then
                    template.FirstPageFooter |> Option.orElse template.Footer
                else
                    template.Footer
            match footer with
            | Some f ->
                let footerBox = f.Build page.PageNumber totalPages
                let footerY = geom.MarginBottom - 12.0<pt> // Below content area
                renderBox ctx footerBox geom.MarginLeft footerY
            | None -> []

        // Render overlays
        let overlays =
            if page.PageNumber = 1 then
                template.FirstPageOverlays @ template.Overlays
            else
                template.Overlays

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
                    | PageCenter ->
                        ((geom.Width - boxW) / 2.0, (geom.Height - boxH) / 2.0)

                renderBox ctx box x y)

        headerOps @ contentOps @ footerOps @ overlayOps

/// Render all pages and build a PDF document
module PdfBuilder =
    open FsPdf.Doc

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

    /// Build a complete PDF from pages with ImageInfo. Fonts are subsetted
    /// to only the glyphs actually referenced in the rendered ops (plus the
    /// `.notdef` glyph and composite-glyph closure).
    let buildPdfWithImages (fonts: Map<string, Font.TrueTypeFont>) (images: Map<string, ImageInfo>) (pages: Page list) : byte[] =
        let builder = create ()

        // Render all pages first so we can scan for glyph usage *before*
        // committing fonts to the PDF. Page rendering depends on the
        // TrueTypeFont map (for shaping/metrics), not on the FsPdf builder.
        let ctx = {
            Fonts = fonts
            Images = images |> Map.map (fun name _ -> name)
            FillColor = Color.black
            CurrentFont = None
            CurrentFontSize = 0.0
        }
        let totalPages = List.length pages
        let renderedPages =
            pages
            |> List.map (fun page ->
                let geom = page.Template.Geometry
                let ops = Render.renderPage ctx page totalPages
                geom, ops)

        // Scan ops to learn which glyphs each font actually used.
        let usage = collectGlyphUsage (renderedPages |> List.map snd)

        // Only register fonts that the rendered ops actually reference.
        // Fonts loaded via Config but never drawn are dropped entirely.
        // For each kept font, capture the compacting subsetter's GID remap
        // (oldGid → newGid) so we can rewrite the content streams below.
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

        // Apply per-font GID remaps to content-stream operands. The
        // subsetter renumbered glyphs to 0..N-1; ops still hold the
        // original GIDs. This walks each page's ops once, tracking the
        // current font, and rewrites ShowTextHex / ShowTextHexWithKern
        // operands accordingly. Fonts with an identity (empty) remap pass
        // through unchanged.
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
                | DrawOp.SetFont (name, size) ->
                    currentRemap <- Map.tryFind name remaps |> Option.defaultValue Map.empty
                    op
                | DrawOp.ShowTextHex hex when not (Map.isEmpty currentRemap) ->
                    DrawOp.ShowTextHex (remapHex currentRemap hex)
                | DrawOp.ShowTextHexWithKern pairs when not (Map.isEmpty currentRemap) ->
                    let remapped =
                        pairs
                        |> Array.map (fun (gid, kern) ->
                            let newGid =
                                Map.tryFind gid currentRemap |> Option.defaultValue 0
                            newGid, kern)
                    DrawOp.ShowTextHexWithKern remapped
                | _ -> op)

        let remappedPages =
            renderedPages |> List.map (fun (geom, ops) -> geom, remapOps ops)

        // Load images (JPEG and PNG)
        for KeyValue(name, imgInfo) in images do
            match imgInfo.Format with
            | Jpeg -> addJpeg builder name imgInfo.Data |> ignore
            | Png -> addPng builder name imgInfo.Data |> ignore

        // Commit pages to the builder.
        let imageNames = images |> Map.keys |> List.ofSeq
        for (geom, ops) in remappedPages do
            addPage builder (float geom.Width, float geom.Height) usedFontNames imageNames ops
            |> ignore

        toBytes builder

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

        let vitems = doc.Elements |> List.collect (Layout.Layout.layoutElement ctx)

        // Break into pages
        let pageParams = {
            PageBreakParams.defaults with
                Template = doc.PageTemplate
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

        let vitems = doc.Elements |> List.collect (Layout.Layout.layoutElement ctx)

        // Break into pages
        let pageParams = {
            PageBreakParams.defaults with
                Template = doc.PageTemplate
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
