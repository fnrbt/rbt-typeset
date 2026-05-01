/// Rendering for the deterministic Typeset wire document model.
namespace Typeset.Wire

open Typeset
open Typeset.Breaking
open Typeset.Document
open Typeset.Boxes
open Typeset.Layout
open Typeset.Pages
open Typeset.Shaping
open Typeset.Styles

module Render =
    let private toPt (value: Length) : float<pt> = Length.toPoints value * 1.0<pt>

    let private toColor (color: Wire.Color) : Typeset.Color =
        Typeset.Colors.rgba (float color.R / 255.0) (float color.G / 255.0) (float color.B / 255.0) (float color.A / 255.0)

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

    let private toParagraphTextStyle (style: Wire.TextStyle) : Styles.TextStyle = {
        FontName = style.FontName
        FontSize = toPt style.FontSize
        Color = toColor style.Color
        Tracking = 0.0<pt>
        Leading = None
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
            KeepWithNext = false
            KeepTogether = false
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

    let private toSpan = function
        | Wire.Text (text, style) -> Some (TextSpan.Span (toSpanStyle style, text))
        | Wire.InlineImage _ -> None

    let private paragraphToElements (para: Wire.Paragraph) : Element list =
        let textSpans = para.Inlines |> List.choose toSpan
        let textElements =
            if List.isEmpty textSpans then []
            else [RichParagraph (textSpans, toParagraphStyle para)]
        let imageElements =
            para.Inlines
            |> List.choose (function
                | Wire.InlineImage (assetId, width, height) -> Some (Raw [Box.image assetId (toPt width) (toPt height)])
                | Wire.Text _ -> None)
        textElements @ imageElements

    let private toBorder (stroke: Wire.StrokeStyle) : Typeset.BorderStyle = {
        Color = toColor stroke.Color
        Width = toPt stroke.Width
    }

    let private toCellStyle (style: Wire.CellStyle) : TableCellStyle = {
        Text = toParagraphTextStyle style.Text
        Alignment = toAlignment style.Alignment
        VerticalAlign =
            match style.VerticalAlignment with
            | Wire.Top -> Top
            | Wire.Middle -> Middle
            | Wire.Bottom -> Bottom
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

    let rec private toElements (block: Wire.Block) : Element list =
        match block with
        | Wire.Paragraph para -> paragraphToElements para
        | Wire.Table table -> [Table (toTable table)]
        | Wire.ImageBlock (assetId, width, height) -> [Raw [Box.image assetId (toPt width) (toPt height)]]
        | Wire.DrawingBlock _ -> invalidOp "Typeset wire drawing blocks are not supported by the flow renderer yet"
        | Wire.PageBreak -> [PageBreak]
        | Wire.SetRunningContent (target, distance, blocks) -> [SetRunningContent (toRunningContentTarget target, toPt distance, blocks |> List.collect toElements)]
        | Wire.PlacedBlock (rect, blocks) -> [PlacedBlock (toPt rect.X, toPt rect.Y, toPt rect.Width, toPt rect.Height, blocks |> List.collect toElements)]

    and private toCell (cell: Wire.TableCell) : Document.TableCell = {
        Content = cell.Blocks |> List.collect toElements
        ColSpan = max 1 cell.ColSpan
        RowSpan = max 1 cell.RowSpan
        Style = Some (toCellStyle cell.Style)
    }

    and private toTable (table: Wire.Table) : TableDef = {
        Columns = table.Columns |> List.map (fun column -> { Width = Fixed (toPt column.Width); Alignment = toAlignment column.Alignment })
        HeaderRows = table.HeaderRows |> List.map (fun row -> { Cells = row.Cells |> List.map toCell; CanSplit = row.CanSplit })
        BodyRows = table.BodyRows |> List.map (fun row -> { Cells = row.Cells |> List.map toCell; CanSplit = row.CanSplit })
        FooterRows = table.FooterRows |> List.map (fun row -> { Cells = row.Cells |> List.map toCell; CanSplit = row.CanSplit })
        SpaceBefore = toPt table.SpaceBefore
        SpaceAfter = toPt table.SpaceAfter
    }

    let private loadFsPdfFonts (config: Typeset.Typeset.Config) : Map<string, FsPdf.Font.TrueTypeFont> =
        config.Fonts
        |> Map.map (fun _ source ->
            match source with
            | Typeset.Typeset.FontPath path -> FsPdf.Font.loadTrueType path
            | Typeset.Typeset.FontBytes bytes -> FsPdf.Font.parseTrueType bytes)

    let private loadNativeFonts (config: Typeset.Typeset.Config) : Map<string, global.Shaper.Shaper.ParsedFont> =
        config.Fonts
        |> Map.map (fun _ source ->
            match source with
            | Typeset.Typeset.FontPath path -> System.IO.File.ReadAllBytes path |> global.Shaper.Shaper.parseFont
            | Typeset.Typeset.FontBytes bytes -> global.Shaper.Shaper.parseFont bytes)

    let private runningBox (ctx: LayoutContext) blocks =
        let items = blocks |> List.collect (toElements >> List.collect (Layout.layoutElement ctx))
        let height = items |> List.sumBy VItem.height
        Box.VBox (items, ctx.ContentWidth, height, 0.0<pt>)

    let private toRunningContent (ctx: LayoutContext) distance blocks =
        if List.isEmpty blocks then
            None
        else
            let box = runningBox ctx blocks
            Some {
                Height = Box.totalHeight box
                Distance = toPt distance
                Build = fun _ _ -> box
            }

    let private toPageGeometry (page: Wire.Page) = {
        Width = toPt page.Width
        Height = toPt page.Height
        MarginTop = toPt page.MarginTop
        MarginRight = toPt page.MarginRight
        MarginBottom = toPt page.MarginBottom
        MarginLeft = toPt page.MarginLeft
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

    let private addAsset (config: Typeset.Typeset.Config) (asset: Wire.Asset) =
        match asset.Kind with
        | Wire.Font -> { config with Fonts = config.Fonts.Add(asset.Id, Typeset.Typeset.FontBytes asset.Data) }
        | Wire.FontRef -> config
        | Wire.Png
        | Wire.Jpeg ->
            match Typeset.ImageInfo.fromBytes asset.Data with
            | Some image -> { config with Images = config.Images.Add(asset.Id, image) }
            | None -> invalidOp (sprintf "Invalid image asset '%s'" asset.Id)

    let toTypesetDocumentWithConfig (config: Typeset.Typeset.Config) (doc: Wire.Document) : Document.Document =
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
        {
        Document.empty with
            PageTemplate = toPageTemplate ctx doc.Page
            Elements = doc.Blocks |> List.collect toElements
        }

    let toTypesetDocument (doc: Wire.Document) : Document.Document =
        toTypesetDocumentWithConfig Typeset.Typeset.defaultConfig doc

    let toConfig (baseConfig: Typeset.Typeset.Config) (doc: Wire.Document) : Typeset.Typeset.Config =
        (baseConfig, doc.Assets)
        ||> List.fold addAsset

    let toPdfBytes (config: Typeset.Typeset.Config) (doc: Wire.Document) : byte[] =
        let config = toConfig config doc
        let nativeFonts = loadNativeFonts config
        let shaper = NativeShaper.fromFonts nativeFonts
        let fonts = loadFsPdfFonts config
        let typesetDoc = toTypesetDocumentWithConfig config doc
        Typeset.Render.PdfBuilder.buildFromDocumentWithOptionsAndImages shaper None Breaking.BuildLines.HangingPunctuationConfig.disabled typesetDoc fonts config.Images

    let decodeToPdfBytes config bytes =
        Codec.decode bytes |> toPdfBytes config
