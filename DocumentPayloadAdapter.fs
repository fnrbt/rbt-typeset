/// Transitional adapter for serialized Typeset document payloads.
namespace Rbt.Typeset.Wire

open Rbt.Typeset
open Rbt.Typeset.Breaking
open Rbt.Typeset.Document
open Rbt.Typeset.Boxes
open Rbt.Typeset.Layout
open Rbt.Typeset.Pages
open Rbt.Typeset.Shaping
open Rbt.Typeset.Styles

module internal Adapter =
    let private toPt (value: Length) : float<pt> = Length.toPoints value * 1.0<pt>

    let private toColor (color: Wire.Color) : Rbt.Typeset.Color =
        Rbt.Typeset.Colors.rgba (float color.R / 255.0) (float color.G / 255.0) (float color.B / 255.0) (float color.A / 255.0)

    let private toImageCrop (crop: Wire.ImageCrop) =
        let scale = 1000000.0
        global.Rbt.Typeset.ImageCrop.create (float crop.Left / scale) (float crop.Top / scale) (float crop.Right / scale) (float crop.Bottom / scale)

    let private toPoint (point: Wire.Point) : Drawing.Point = { X = toPt point.X; Y = toPt point.Y }
    let private toRect (rect: Wire.Rect) : Drawing.Rect = { X = toPt rect.X; Y = toPt rect.Y; Width = toPt rect.Width; Height = toPt rect.Height }
    let private toPath = List.map (function
        | MoveTo point -> Drawing.PathSegment.MoveTo (toPoint point)
        | LineTo point -> Drawing.PathSegment.LineTo (toPoint point)
        | CubicTo (a, b, c) -> Drawing.PathSegment.CubicTo (toPoint a, toPoint b, toPoint c)
        | ClosePath -> Drawing.PathSegment.ClosePath)
    let private toFillRule = function
        | NonZero -> Drawing.FillRule.NonZero
        | EvenOdd -> Drawing.FillRule.EvenOdd
    let private toDrawingStroke (stroke: StrokeStyle) : Drawing.StrokeStyle = {
        Color = toColor stroke.Color
        Width = toPt stroke.Width
        Cap = Drawing.LineCap.Butt
        Join = Drawing.LineJoin.Miter
        MiterLimit = 10.0
        Dash = stroke.Dash |> List.map toPt
        DashOffset = toPt stroke.DashOffset
    }
    let private toDrawingCommand = function
        | Wire.FillRect (color, rect) -> Drawing.DrawCommand.FillRect (toColor color, toRect rect)
        | Wire.StrokeRect (style, rect) -> Drawing.DrawCommand.StrokeRect (toDrawingStroke style, toRect rect)
        | Wire.FillPath (color, rule, path) -> Drawing.DrawCommand.FillPath (toColor color, toFillRule rule, toPath path)
        | Wire.StrokePath (style, path) -> Drawing.DrawCommand.StrokePath (toDrawingStroke style, toPath path)
        | Wire.DrawImage (name, rect) -> Drawing.DrawCommand.DrawImage (name, toRect rect)
        | Wire.DrawCroppedImage (name, crop, rect) -> Drawing.DrawCommand.DrawCroppedImage (name, toImageCrop crop, toRect rect)
        | Wire.SaveState -> Drawing.DrawCommand.SaveState
        | Wire.RestoreState -> Drawing.DrawCommand.RestoreState
        | Wire.Transform (a, b, c, d, e, f) ->
            Drawing.DrawCommand.Transform { A = float a / 1000000.0; B = float b / 1000000.0; C = float c / 1000000.0; D = float d / 1000000.0; E = toPt e; F = toPt f }

    let private toAlignment = function
        | Wire.Left -> RaggedRight
        | Wire.Center -> Centered
        | Wire.Right -> RaggedLeft
        | Wire.Justify -> Justified

    let private toRunningContentTarget = function
        | Wire.Header -> RunningHeader
        | Wire.Footer -> RunningFooter
        | Wire.FirstPageHeader -> RunningFirstPageHeader
        | Wire.FirstPageFooter -> RunningFirstPageFooter
        | Wire.EvenPageHeader -> RunningEvenPageHeader
        | Wire.EvenPageFooter -> RunningEvenPageFooter

    let private toPageGeometry (page: Wire.Page) = {
        Width = toPt page.Width
        Height = toPt page.Height
        MarginTop = toPt page.MarginTop
        MarginRight = toPt page.MarginRight
        MarginBottom = toPt page.MarginBottom
        MarginLeft = toPt page.MarginLeft
    }

    let private toPlacementReference = function
        | Wire.Page -> PlacementReference.Page
        | Wire.ContentBox -> PlacementReference.ContentBox

    let private toPadding (padding: Wire.Padding) : Styles.Padding = {
        Top = toPt padding.Top
        Right = toPt padding.Right
        Bottom = toPt padding.Bottom
        Left = toPt padding.Left
    }

    let private toFlowBehavior : Wire.FlowBehavior -> FlowBehavior = function
        | Wire.Overlay -> Overlay
        | Wire.BehindFlow -> BehindFlow
        | Wire.ExcludeFlow (Wire.WrapLeft, margin) -> ExcludeFlow (WrapLeft, toPadding margin)
        | Wire.ExcludeFlow (Wire.WrapRight, margin) -> ExcludeFlow (WrapRight, toPadding margin)

    let private toParagraphTextStyle (style: Wire.TextStyle) : Styles.TextStyle = {
        FontName = style.FontName
        FontSize = toPt style.FontSize
        Color = toColor style.Color
        Tracking = 0.0<pt>
        Leading = style.Leading |> Option.map toPt
        LineHeightMultiplier = style.LineHeightMultiplier
    }

    let private toParagraphStyle (para: Wire.Paragraph) =
        Some {
            Text = toParagraphTextStyle para.Style
            Alignment = toAlignment para.Alignment
            FirstLineIndent = toPt para.FirstLineIndent
            LeftIndent = toPt para.LeftIndent
            RightIndent = toPt para.RightIndent
            SpaceBefore = toPt para.SpaceBefore
            SpaceAfter = toPt para.SpaceAfter
            BackgroundColor = para.Background |> Option.map toColor
            KeepWithNext = para.KeepWithNext
            KeepTogether = para.KeepTogether
        }

    let private toSpanStyle (style: Wire.TextStyle) : SpanStyle = {
        FontName = Some style.FontName
        FontSize = Some (toPt style.FontSize)
        Bold = false
        Italic = false
        Color = Some (toColor style.Color)
        Background = style.Background |> Option.map toColor
        Decoration =
            match style.Decoration with
            | Wire.NoDecoration -> TextDecoration.NoDecoration
            | Wire.Underline -> TextDecoration.Underline
            | Wire.Strikethrough -> TextDecoration.Strikethrough
            | Wire.UnderlineStrikethrough -> TextDecoration.UnderlineStrikethrough
        UnderlineOffset = Some (toPt style.UnderlineOffset)
        UnderlineThickness = Some (toPt style.UnderlineThickness)
        StrikethroughOffset = Some (toPt style.StrikethroughOffset)
        StrikethroughThickness = Some (toPt style.StrikethroughThickness)
        Baseline =
            let shift = toPt style.BaselineShift
            if shift = 0.0<pt> then BaselineShift.Normal else BaselineShift.Shift shift
    }

    let private toSpanForPage page = function
        | Wire.Text (text, style) -> Some (TextSpan.Span (toSpanStyle style, text))
        | Wire.PageNumberText (fallback, style) ->
            match page with
            | Some (pageNum, _) -> Some (TextSpan.Span (toSpanStyle style, string pageNum))
            | None -> Some (TextSpan.PageNumber (fallback, toSpanStyle style))
        | Wire.PageCountText (fallback, style) ->
            match page with
            | Some (_, totalPages) -> Some (TextSpan.Span (toSpanStyle style, string totalPages))
            | None -> Some (TextSpan.PageCount (fallback, toSpanStyle style))
        | Wire.InlineImage (assetId, width, height) -> Some (TextSpan.InlineImage (assetId, toPt width, toPt height))
        | Wire.InlineCroppedImage (assetId, crop, width, height) -> Some (TextSpan.InlineCroppedImage (assetId, toImageCrop crop, toPt width, toPt height))

    let private paragraphToElementsForPage page (para: Wire.Paragraph) : Element list =
        let textSpans = para.Inlines |> List.choose (toSpanForPage page)
        let hasLayoutMetadata =
            para.Alignment <> Wire.Left
            || para.LeftIndent <> Wire.Length.ofPoints 0.0
            || para.RightIndent <> Wire.Length.ofPoints 0.0
            || para.FirstLineIndent <> Wire.Length.ofPoints 0.0
        if List.isEmpty textSpans && not hasLayoutMetadata then []
        else [RichParagraph (textSpans, toParagraphStyle para)]

    let private cellParagraphToElementsForPage page (para: Wire.Paragraph) : Element list =
        let textSpans = para.Inlines |> List.choose (toSpanForPage page)
        if List.isEmpty textSpans then [] else [RichParagraph (textSpans, toParagraphStyle para)]

    let private toBorder (stroke: Wire.StrokeStyle) : Rbt.Typeset.BorderStyle = {
        Color = toColor stroke.Color
        Width = toPt stroke.Width
    }

    let private toCellStyle (style: Wire.CellStyle) : TableCellStyle = {
        Text = toParagraphTextStyle style.Text
        Alignment = toAlignment style.Alignment
        VerticalAlign =
            match style.VerticalAlignment with
            | Wire.Top -> Styles.Top
            | Wire.Middle -> Styles.Middle
            | Wire.Bottom -> Styles.Bottom
        BackgroundColor = style.Background |> Option.map toColor
        BorderTop = style.BorderTop |> Option.map toBorder
        BorderRight = style.BorderRight |> Option.map toBorder
        BorderBottom = style.BorderBottom |> Option.map toBorder
        BorderLeft = style.BorderLeft |> Option.map toBorder
        PaddingTop = toPt style.PaddingTop
        PaddingRight = toPt style.PaddingRight
        PaddingBottom = toPt style.PaddingBottom
        PaddingLeft = toPt style.PaddingLeft
    }

    let rec private toElementsForPage page (block: Wire.Block) : Element list =
        match block with
        | Wire.Paragraph para -> paragraphToElementsForPage page para
        | Wire.Table table -> [Element.Table (toTableForPage page table)]
        | Wire.ImageBlock (assetId, width, height) -> [Element.Raw [Box.image assetId (toPt width) (toPt height)]]
        | Wire.CroppedImageBlock (assetId, crop, width, height) -> [Element.Raw [Box.croppedImage assetId (toImageCrop crop) (toPt width) (toPt height)]]
        | Wire.DrawingBlock drawing -> [Element.DrawingBlock (toPt drawing.Width, toPt drawing.Height, drawing.Commands |> List.map toDrawingCommand)]
        | Wire.PageBreak -> [Element.PageBreak]
        | Wire.SetRunningContent (target, distance, blocks) -> [Element.SetRunningContent (toRunningContentTarget target, toPt distance, blocks |> List.collect (toElementsForPage page))]
        | Wire.PlacedBlock (rect, blocks) -> [Element.PlacedBlock (toPt rect.X, toPt rect.Y, toPt rect.Width, toPt rect.Height, blocks |> List.collect (toElementsForPage page))]
        | Wire.PageFootnote blocks -> [Element.PageFootnote (blocks |> List.collect (toElementsForPage page))]
        | Wire.PositionedBlock positioned ->
            [Element.PositionedBlock {
                Reference = toPlacementReference positioned.Reference
                OffsetX = toPt positioned.OffsetX
                OffsetY = toPt positioned.OffsetY
                Width = toPt positioned.Width
                Height = toPt positioned.Height
                Flow = toFlowBehavior positioned.Flow
                ZIndex = positioned.ZIndex
                Content = positioned.Blocks |> List.collect (toElementsForPage page)
            }]
        | Wire.SetPageGeometry _ -> []
        | Wire.ResetPageNumber number -> [Element.ResetPageNumber number]

    and private toCellForPage page (cell: Wire.TableCell) : Document.TableCell = {
        Content = cell.Blocks |> List.collect (function | Wire.Paragraph para -> cellParagraphToElementsForPage page para | block -> toElementsForPage page block)
        ColSpan = max 1 cell.ColSpan
        RowSpan = max 1 cell.RowSpan
        Style = Some (toCellStyle cell.Style)
    }

    and private toTableForPage page (table: Wire.Table) : TableDef = {
        Columns = table.Columns |> List.map (fun column -> { Width = Fixed (toPt column.Width); Alignment = toAlignment column.Alignment })
        HeaderRows = table.HeaderRows |> List.map (fun row -> { Cells = row.Cells |> List.map (toCellForPage page); MinHeight = row.MinHeight |> Option.map toPt; CanSplit = row.CanSplit })
        BodyRows = table.BodyRows |> List.map (fun row -> { Cells = row.Cells |> List.map (toCellForPage page); MinHeight = row.MinHeight |> Option.map toPt; CanSplit = row.CanSplit })
        FooterRows = table.FooterRows |> List.map (fun row -> { Cells = row.Cells |> List.map (toCellForPage page); MinHeight = row.MinHeight |> Option.map toPt; CanSplit = row.CanSplit })
        SpaceBefore = toPt table.SpaceBefore
        SpaceAfter = toPt table.SpaceAfter
    }

    let private toElements block = toElementsForPage None block

    let private loadFsPdfFonts (config: Rbt.Typeset.Typeset.Config) : Map<string, Rbt.Pdf.Font.TrueTypeFont> =
        config.Fonts
        |> Map.map (fun _ source ->
            match source with
            | Rbt.Typeset.Typeset.FontPath path -> Rbt.Pdf.Font.loadTrueType path
            | Rbt.Typeset.Typeset.FontBytes bytes -> Rbt.Pdf.Font.parseTrueType bytes)

    let private loadNativeFonts (config: Rbt.Typeset.Typeset.Config) : Map<string, global.Rbt.Shaper.Shaper.ParsedFont> =
        config.Fonts
        |> Map.map (fun _ source ->
            match source with
            | Rbt.Typeset.Typeset.FontPath path -> System.IO.File.ReadAllBytes path |> global.Rbt.Shaper.Shaper.parseFont
            | Rbt.Typeset.Typeset.FontBytes bytes -> global.Rbt.Shaper.Shaper.parseFont bytes)

    let private runningBox (ctx: LayoutContext) page blocks =
        let items = blocks |> List.collect (toElementsForPage page >> List.collect (Layout.layoutElement ctx))
        let height = items |> List.sumBy VItem.height
        Box.VBox (items, ctx.ContentWidth, height, 0.0<pt>)

    let private toRunningContent (ctx: LayoutContext) distance blocks =
        if List.isEmpty blocks then
            None
        else
            let box = runningBox ctx None blocks
            Some {
                Height = Box.totalHeight box
                Distance = toPt distance
                Build = fun pageNum totalPages -> runningBox ctx (Some (pageNum, totalPages)) blocks
            }

    let private toPageTemplate (ctx: LayoutContext) (page: Wire.Page) =
        { PageTemplate.defaults with
            Geometry = toPageGeometry page
            Header = toRunningContent ctx page.HeaderDistance page.HeaderBlocks
            Footer = toRunningContent ctx page.FooterDistance page.FooterBlocks
            FirstPageHeader = toRunningContent ctx page.HeaderDistance page.FirstPageHeaderBlocks
            FirstPageFooter = toRunningContent ctx page.FooterDistance page.FirstPageFooterBlocks
            EvenPageHeader = toRunningContent ctx page.HeaderDistance page.EvenPageHeaderBlocks
            EvenPageFooter = toRunningContent ctx page.FooterDistance page.EvenPageFooterBlocks
        }

    let private initialRunningContent (page: Wire.Page) =
        [
            Wire.Header, page.HeaderDistance, page.HeaderBlocks
            Wire.Footer, page.FooterDistance, page.FooterBlocks
            Wire.FirstPageHeader, page.HeaderDistance, page.FirstPageHeaderBlocks
            Wire.FirstPageFooter, page.FooterDistance, page.FirstPageFooterBlocks
            Wire.EvenPageHeader, page.HeaderDistance, page.EvenPageHeaderBlocks
            Wire.EvenPageFooter, page.FooterDistance, page.EvenPageFooterBlocks
        ]
        |> List.choose (fun (target, distance, blocks) ->
            if List.isEmpty blocks then None
            else Some { Target = toRunningContentTarget target; Distance = toPt distance; Content = blocks |> List.collect toElements })

    let private sectionsFromBlocks (initialTemplate: PageTemplate) initialRunning blocks =
        let withoutRunningContent template =
            { template with
                Header = None
                Footer = None
                FirstPageHeader = None
                FirstPageFooter = None
                EvenPageHeader = None
                EvenPageFooter = None }

        let replaceRunning content running =
            content :: (running |> List.filter (fun item -> item.Target <> content.Target))

        let runningContent target distance blocks = {
            Target = toRunningContentTarget target
            Distance = toPt distance
            Content = blocks |> List.collect toElements
        }

        let finishSection template running restart elements =
            { PageTemplate = template; InitialRunningContent = running; PageNumberStart = restart; Elements = elements }

        let startsNewSection current =
            match List.rev current with
            | PageBreak :: _ -> true
            | _ -> false

        let rec loop template running restart current acc remaining =
            match remaining with
            | [] -> List.rev (finishSection template running restart current :: acc)
            | Wire.SetPageGeometry page :: rest ->
                let nextTemplate = { withoutRunningContent initialTemplate with Geometry = toPageGeometry page }
                loop nextTemplate [] None [] (finishSection template running restart current :: acc) rest
            | Wire.ResetPageNumber number :: rest ->
                if startsNewSection current then
                    loop (withoutRunningContent template) running (Some number) [] (finishSection template running restart current :: acc) rest
                else
                    loop template running (Some number) current acc rest
            | Wire.SetRunningContent (target, distance, blocks) :: rest ->
                let content = runningContent target distance blocks
                if startsNewSection current then
                    loop (withoutRunningContent template) [content] None [] (finishSection template running restart current :: acc) rest
                else
                    loop template (replaceRunning content running) restart current acc rest
            | block :: rest -> loop template running restart (current @ (toElements block)) acc rest

        loop initialTemplate initialRunning None [] [] blocks

    let private addAsset (config: Rbt.Typeset.Typeset.Config) (asset: Wire.Asset) =
        match asset.Kind with
        | Wire.Font -> { config with Fonts = config.Fonts.Add(asset.Id, Rbt.Typeset.Typeset.FontBytes asset.Data) }
        | Wire.FontRef -> config
        | Wire.Png
        | Wire.Jpeg
        | Wire.Gif ->
            match Rbt.Typeset.ImageInfo.fromBytes asset.Data with
            | Some image -> { config with Images = config.Images.Add(asset.Id, image) }
            | None -> invalidOp (sprintf "Invalid image asset '%s'" asset.Id)

    let toTypesetDocumentWithConfig (config: Rbt.Typeset.Typeset.Config) (doc: Wire.Document) : Document.Document =
        let nativeFonts = loadNativeFonts config
        let shaper = NativeShaper.fromFonts nativeFonts
        let contentDoc = {
            Document.empty with
                PageTemplate = { PageTemplate.defaults with Geometry = toPageGeometry doc.Page }
                Elements = doc.Blocks |> List.collect toElements
        }
        let ctx =
            LayoutContext.create shaper contentDoc
            |> LayoutContext.withImages config.Images
        let firstTemplate = toPageTemplate ctx doc.Page
        let runningContent = initialRunningContent doc.Page
        let sections = sectionsFromBlocks firstTemplate runningContent doc.Blocks
        { Document.empty with
            PageTemplate = firstTemplate
            InitialRunningContent = runningContent
            Elements = doc.Blocks |> List.collect toElements
            Sections = sections }

    let toTypesetDocument (doc: Wire.Document) : Document.Document =
        toTypesetDocumentWithConfig Rbt.Typeset.Typeset.defaultConfig doc

    let toConfig (baseConfig: Rbt.Typeset.Typeset.Config) (doc: Wire.Document) : Rbt.Typeset.Typeset.Config =
        (baseConfig, doc.Assets)
        ||> List.fold addAsset

    let toPdfBytes (config: Rbt.Typeset.Typeset.Config) (doc: Wire.Document) : byte[] =
        let config = toConfig config doc
        let nativeFonts = loadNativeFonts config
        let shaper = NativeShaper.fromFonts nativeFonts
        let fonts = loadFsPdfFonts config
        let typesetDoc = toTypesetDocumentWithConfig config doc
        Rbt.Typeset.Render.PdfBuilder.buildFromDocumentWithOptionsAndImages shaper None Breaking.BuildLines.HangingPunctuationConfig.disabled typesetDoc fonts config.Images
