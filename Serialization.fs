/// Binary serialization entry points for Typeset documents.
namespace Rbt.Typeset.Serialization

open System
open Rbt.Typeset
open Rbt.Typeset.Breaking
open Rbt.Typeset.Boxes
open Rbt.Typeset.Document
open Rbt.Typeset.Pages
open Rbt.Typeset.Styles

module Binary =
    type AssetKind =
        | Png
        | Jpeg
        | Font
        | FontRef

    type Asset = {
        Id: string
        Kind: AssetKind
        Data: byte[]
    }

    let private version = 26

    let private length (value: float<pt>) =
        Wire.Length.ofPoints (float value)

    let private color (value: Rbt.Typeset.Color) : Wire.Color =
        let clampByte v = byte (max 0 (min 255 (int (Math.Round(v * 255.0)))))
        { R = clampByte value.R; G = clampByte value.G; B = clampByte value.B; A = clampByte value.A }

    let private wireCrop (crop: ImageCrop) : Wire.ImageCrop =
        let scale = 1000000.0
        {
            Left = int64 (Math.Round(crop.Left * scale, MidpointRounding.AwayFromZero))
            Top = int64 (Math.Round(crop.Top * scale, MidpointRounding.AwayFromZero))
            Right = int64 (Math.Round(crop.Right * scale, MidpointRounding.AwayFromZero))
            Bottom = int64 (Math.Round(crop.Bottom * scale, MidpointRounding.AwayFromZero))
        }

    let private decoration = function
        | TextDecoration.NoDecoration -> Wire.NoDecoration
        | TextDecoration.Underline -> Wire.Underline
        | TextDecoration.Strikethrough -> Wire.Strikethrough
        | TextDecoration.UnderlineStrikethrough -> Wire.UnderlineStrikethrough

    let private textStyle (style: Styles.TextStyle) : Wire.TextStyle = {
        FontName = style.FontName
        FontSize = length style.FontSize
        Bold = false
        Italic = false
        Color = color style.Color
        Background = None
        Decoration = Wire.NoDecoration
        UnderlineOffset = length 0.0<pt>
        UnderlineThickness = length 0.0<pt>
        StrikethroughOffset = length 0.0<pt>
        StrikethroughThickness = length 0.0<pt>
        BaselineShift = length 0.0<pt>
        Leading = style.Leading |> Option.map length
        LineHeightMultiplier = style.LineHeightMultiplier
    }

    let private spanTextStyle (baseStyle: Styles.TextStyle) (spanStyle: SpanStyle) : Wire.TextStyle =
        let baseline =
            match spanStyle.Baseline with
            | BaselineShift.Normal -> 0.0<pt>
            | BaselineShift.Shift shift -> shift
        { textStyle baseStyle with
            FontName = spanStyle.FontName |> Option.defaultValue baseStyle.FontName
            FontSize = spanStyle.FontSize |> Option.defaultValue baseStyle.FontSize |> length
            Bold = spanStyle.Bold
            Italic = spanStyle.Italic
            Color = spanStyle.Color |> Option.defaultValue baseStyle.Color |> color
            Background = spanStyle.Background |> Option.map color
            Decoration = decoration spanStyle.Decoration
            UnderlineOffset = spanStyle.UnderlineOffset |> Option.defaultValue 0.0<pt> |> length
            UnderlineThickness = spanStyle.UnderlineThickness |> Option.defaultValue 0.0<pt> |> length
            StrikethroughOffset = spanStyle.StrikethroughOffset |> Option.defaultValue 0.0<pt> |> length
            StrikethroughThickness = spanStyle.StrikethroughThickness |> Option.defaultValue 0.0<pt> |> length
            BaselineShift = length baseline
            Leading = None
            LineHeightMultiplier = None }

    let private alignment = function
        | RaggedRight -> Wire.Left
        | Centered -> Wire.Center
        | RaggedLeft -> Wire.Right
        | Justified -> Wire.Justify

    let private paragraphStyle (stylesheet: StyleSheet) style =
        style |> Option.defaultValue stylesheet.Body

    let private paragraphFromInlines (style: ParagraphStyle) inlines : Wire.Paragraph = {
        Style = textStyle style.Text
        Alignment = alignment style.Alignment
        SpaceBefore = length style.SpaceBefore
        SpaceAfter = length style.SpaceAfter
        Background = style.BackgroundColor |> Option.map color
        LeftIndent = length style.LeftIndent
        RightIndent = length style.RightIndent
        FirstLineIndent = length style.FirstLineIndent
        KeepWithNext = style.KeepWithNext
        KeepTogether = style.KeepTogether
        Inlines = inlines
    }

    let private paragraph stylesheet text style =
        let style = paragraphStyle stylesheet style
        Wire.Paragraph (paragraphFromInlines style [Wire.Text (text, textStyle style.Text)])

    let private richParagraph stylesheet spans style =
        let style = paragraphStyle stylesheet style
        let inlines =
            spans
            |> List.map (function
                | TextSpan.Plain text -> Wire.Text (text, textStyle style.Text)
                | TextSpan.Bold text -> Wire.Text (text, { textStyle style.Text with FontName = style.Text.FontName + "-Bold"; Bold = true })
                | TextSpan.Italic text -> Wire.Text (text, { textStyle style.Text with FontName = style.Text.FontName + "-Oblique"; Italic = true })
                | TextSpan.BoldItalic text -> Wire.Text (text, { textStyle style.Text with FontName = style.Text.FontName + "-BoldOblique"; Bold = true; Italic = true })
                | TextSpan.Styled (spanStyle, text) -> Wire.Text (text, textStyle spanStyle)
                | TextSpan.Span (spanStyle, text) -> Wire.Text (text, spanTextStyle style.Text spanStyle)
                | TextSpan.InlineImage (name, width, height) -> Wire.InlineImage (name, length width, length height)
                | TextSpan.InlineCroppedImage (name, crop, width, height) -> Wire.InlineCroppedImage (name, wireCrop crop, length width, length height)
                | TextSpan.PageNumber (fallback, spanStyle) -> Wire.PageNumberText (fallback, spanTextStyle style.Text spanStyle)
                | TextSpan.PageCount (fallback, spanStyle) -> Wire.PageCountText (fallback, spanTextStyle style.Text spanStyle))
        Wire.Paragraph (paragraphFromInlines style inlines)

    let private tableCellStyle (style: TableCellStyle) : Wire.CellStyle =
        let border (border: Rbt.Typeset.BorderStyle) : Wire.StrokeStyle = {
            Color = color border.Color
            Width = length border.Width
            Dash = []
            DashOffset = length 0.0<pt>
        }
        {
            Text = textStyle style.Text
            Alignment = alignment style.Alignment
            VerticalAlignment =
                match style.VerticalAlign with
                | VAlign.Top | VAlign.Baseline -> Wire.Top
                | VAlign.Middle -> Wire.Middle
                | VAlign.Bottom -> Wire.Bottom
            Background = style.BackgroundColor |> Option.map color
            BorderTop = style.BorderTop |> Option.map border
            BorderRight = style.BorderRight |> Option.map border
            BorderBottom = style.BorderBottom |> Option.map border
            BorderLeft = style.BorderLeft |> Option.map border
            PaddingTop = length style.PaddingTop
            PaddingRight = length style.PaddingRight
            PaddingBottom = length style.PaddingBottom
            PaddingLeft = length style.PaddingLeft
        }

    let private dim contentWidth = function
        | Fixed value -> length value
        | Percent value -> length (contentWidth * float value)
        | Fill -> length contentWidth
        | Content -> length 0.0<pt>

    let private pageGeometry (geometry: PageGeometry) : Wire.Page = {
        Width = length geometry.Width
        Height = length geometry.Height
        MarginTop = length geometry.MarginTop
        MarginRight = length geometry.MarginRight
        MarginBottom = length geometry.MarginBottom
        MarginLeft = length geometry.MarginLeft
        HeaderDistance = length 0.0<pt>
        FooterDistance = length 0.0<pt>
        HeaderBlocks = []
        FooterBlocks = []
        FirstPageHeaderBlocks = []
        FirstPageFooterBlocks = []
        EvenPageHeaderBlocks = []
        EvenPageFooterBlocks = []
    }

    let private assetKind = function
        | AssetKind.Png -> Wire.Png
        | AssetKind.Jpeg -> Wire.Jpeg
        | AssetKind.Font -> Wire.Font
        | AssetKind.FontRef -> Wire.FontRef

    let private asset (asset: Asset) : Wire.Asset = {
        Id = asset.Id
        Kind = assetKind asset.Kind
        Data = asset.Data
    }

    let private wirePoint (point: Drawing.Point) : Wire.Point = { X = length point.X; Y = length point.Y }
    let private wireRect (rect: Drawing.Rect) : Wire.Rect = { X = length rect.X; Y = length rect.Y; Width = length rect.Width; Height = length rect.Height }
    let private wirePath = List.map (function
        | Drawing.PathSegment.MoveTo point -> Wire.MoveTo (wirePoint point)
        | Drawing.PathSegment.LineTo point -> Wire.LineTo (wirePoint point)
        | Drawing.PathSegment.CubicTo (a, b, c) -> Wire.CubicTo (wirePoint a, wirePoint b, wirePoint c)
        | Drawing.PathSegment.ClosePath -> Wire.ClosePath)
    let private wireFillRule = function
        | Drawing.FillRule.NonZero -> Wire.NonZero
        | Drawing.FillRule.EvenOdd -> Wire.EvenOdd
    let private wireStroke (style: Drawing.StrokeStyle) : Wire.StrokeStyle = {
        Color = color style.Color
        Width = length style.Width
        Dash = style.Dash |> List.map length
        DashOffset = length style.DashOffset
    }
    let private wireDrawingCommand = function
        | Drawing.DrawCommand.FillRect (colorValue, rect) -> Wire.FillRect (color colorValue, wireRect rect)
        | Drawing.DrawCommand.StrokeRect (style, rect) -> Wire.StrokeRect (wireStroke style, wireRect rect)
        | Drawing.DrawCommand.FillPath (colorValue, rule, path) -> Wire.FillPath (color colorValue, wireFillRule rule, wirePath path)
        | Drawing.DrawCommand.StrokePath (style, path) -> Wire.StrokePath (wireStroke style, wirePath path)
        | Drawing.DrawCommand.DrawImage (name, rect) -> Wire.DrawImage (name, wireRect rect)
        | Drawing.DrawCommand.DrawCroppedImage (name, crop, rect) -> Wire.DrawCroppedImage (name, wireCrop crop, wireRect rect)
        | Drawing.DrawCommand.SaveState -> Wire.SaveState
        | Drawing.DrawCommand.RestoreState -> Wire.RestoreState
        | Drawing.DrawCommand.Transform transform -> Wire.Transform (int64 (Math.Round(transform.A * 1000000.0)), int64 (Math.Round(transform.B * 1000000.0)), int64 (Math.Round(transform.C * 1000000.0)), int64 (Math.Round(transform.D * 1000000.0)), length transform.E, length transform.F)
        | Drawing.DrawCommand.DrawText _ -> invalidOp "DrawText commands cannot be serialized as deterministic document drawing blocks."
        // TODO: give labels a wire form when a wire consumer needs labelled drawings.
        | Drawing.DrawCommand.DrawLabel _ -> invalidOp "DrawLabel commands have no wire form yet."

    let private wirePlacementReference = function
        | PlacementReference.Page -> Wire.Page
        | PlacementReference.ContentBox -> Wire.ContentBox

    let private wirePadding (padding: Padding) : Wire.Padding = {
        Top = length padding.Top
        Right = length padding.Right
        Bottom = length padding.Bottom
        Left = length padding.Left
    }

    let private wireFlowBehavior = function
        | FlowBehavior.Overlay -> Wire.Overlay
        | FlowBehavior.BehindFlow -> Wire.BehindFlow
        | FlowBehavior.ExcludeFlow (WrapLeft, margin) -> Wire.ExcludeFlow (Wire.WrapLeft, wirePadding margin)
        | FlowBehavior.ExcludeFlow (WrapRight, margin) -> Wire.ExcludeFlow (Wire.WrapRight, wirePadding margin)

    let private wireRunningContentTarget = function
        | RunningHeader -> Wire.Header
        | RunningFooter -> Wire.Footer
        | RunningFirstPageHeader -> Wire.FirstPageHeader
        | RunningFirstPageFooter -> Wire.FirstPageFooter
        | RunningEvenPageHeader -> Wire.EvenPageHeader
        | RunningEvenPageFooter -> Wire.EvenPageFooter

    let rec private blocksFromElements stylesheet geometry elements =
        elements |> List.collect (blockFromElement stylesheet geometry)

    and private blockFromElement stylesheet geometry element =
        let contentWidth = PageSize.contentWidth geometry
        match element with
        | Element.Paragraph (text, style) -> [paragraph stylesheet text style]
        | Element.RichParagraph (spans, style) -> [richParagraph stylesheet spans style]
        | Element.Heading (level, text) ->
            let style =
                match level with
                | 1 -> stylesheet.Heading1
                | 2 -> stylesheet.Heading2
                | _ -> stylesheet.Heading3
            [paragraph stylesheet text (Some style)]
        | Element.Table table ->
            let row (row: Document.TableRow) : Wire.TableRow = {
                Cells =
                    row.Cells
                    |> List.map (fun cell -> ({
                        Style = tableCellStyle (cell.Style |> Option.defaultValue stylesheet.TableCell)
                        ColSpan = cell.ColSpan
                        RowSpan = cell.RowSpan
                        Blocks = blocksFromElements stylesheet geometry cell.Content
                    }: Wire.TableCell))
                CanSplit = row.CanSplit
                MinHeight = row.MinHeight |> Option.map length
            }
            [Wire.Table {
                Columns = table.Columns |> List.map (fun col -> { Width = dim contentWidth col.Width; Alignment = alignment col.Alignment })
                SpaceBefore = length table.SpaceBefore
                SpaceAfter = length table.SpaceAfter
                HeaderRows = table.HeaderRows |> List.map row
                BodyRows = table.BodyRows |> List.map row
                FooterRows = table.FooterRows |> List.map row
            }]
        | Element.Image (name, width, None) -> [Wire.ImageBlock (name, dim contentWidth width, length 0.0<pt>)]
        | Element.Image (name, width, Some caption) -> [Wire.ImageBlock (name, dim contentWidth width, length 0.0<pt>); paragraph stylesheet caption None]
        | Element.PageBreak -> [Wire.PageBreak]
        | Element.VerticalSpace amount -> [paragraph stylesheet "" (Some { stylesheet.Body with SpaceBefore = amount; SpaceAfter = 0.0<pt> })]
        | Element.SetRunningContent (target, distance, content) ->
            [Wire.SetRunningContent (wireRunningContentTarget target, length distance, blocksFromElements stylesheet geometry content)]
        | Element.PositionedBlock positioned ->
            [Wire.PositionedBlock {
                Reference = wirePlacementReference positioned.Reference
                OffsetX = length positioned.OffsetX
                OffsetY = length positioned.OffsetY
                Width = length positioned.Width
                Height = length positioned.Height
                Flow = wireFlowBehavior positioned.Flow
                ZIndex = positioned.ZIndex
                Blocks = blocksFromElements stylesheet geometry positioned.Content
            }]
        | Element.PlacedBlock (x, y, width, height, content) ->
            [Wire.PlacedBlock ({ X = length x; Y = length y; Width = length width; Height = length height }, blocksFromElements stylesheet geometry content)]
        | Element.PageFootnote content -> [Wire.PageFootnote (blocksFromElements stylesheet geometry content)]
        | Element.DrawingBlock (width, height, commands) -> [Wire.DrawingBlock { Width = length width; Height = length height; Commands = commands |> List.map wireDrawingCommand }]
        | Element.Raw _ -> invalidOp "Raw boxes cannot be serialized as deterministic document payloads."
        | Element.BulletList _
        | Element.NumberedList _
        | Element.BlockQuote _
        | Element.CodeBlock _
        | Element.HorizontalRule _
        | Element.Styled _
        | Element.Columns _
        | Element.Flex _
        | Element.DropCapParagraph _
        | Element.MarginNote _
        | Element.Float _
        | Element.Wrap _
        | Element.Container _
        | Element.ResetPageNumber _
        | Element.SetPageFormat _ -> invalidOp "This Typeset document element is not yet supported by deterministic document serialization."

    let private blocksFromSections stylesheet (doc: Document.Document) =
        let runningBlocks geometry (running: RunningContentDefinition list) =
            running
            |> List.map (fun content ->
                Wire.SetRunningContent (wireRunningContentTarget content.Target, length content.Distance, blocksFromElements stylesheet geometry content.Content))
        match Document.Document.effectiveSections doc with
        | [] -> []
        | first :: rest ->
            let mutable previousTemplate = first.PageTemplate
            let mutable blocks = blocksFromElements stylesheet first.PageTemplate.Geometry first.Elements
            for section in rest do
                blocks <- blocks @ [Wire.PageBreak]
                if previousTemplate.Geometry <> section.PageTemplate.Geometry then
                    // Sections are the authoring concept; page-geometry records are deterministic payload transitions.
                    blocks <- blocks @ [Wire.SetPageGeometry (pageGeometry section.PageTemplate.Geometry)]
                match section.PageNumberStart with
                | Some number -> blocks <- blocks @ [Wire.ResetPageNumber number]
                | None -> ()
                blocks <- blocks @ runningBlocks section.PageTemplate.Geometry section.InitialRunningContent
                blocks <- blocks @ blocksFromElements stylesheet section.PageTemplate.Geometry section.Elements
                previousTemplate <- section.PageTemplate
            blocks

    let private pageRunningContent stylesheet geometry (doc: Document.Document) (page: Wire.Page) : Wire.Page =
        let blocksFor target =
            Document.Document.firstInitialRunningContent doc
            |> List.tryFind (fun content -> content.Target = target)
            |> Option.map (fun content -> length content.Distance, blocksFromElements stylesheet geometry content.Content)
            |> Option.defaultValue (length 0.0<pt>, [])
        let headerDistance, headerBlocks = blocksFor RunningHeader
        let footerDistance, footerBlocks = blocksFor RunningFooter
        let firstHeaderDistance, firstHeaderBlocks = blocksFor RunningFirstPageHeader
        let firstFooterDistance, firstFooterBlocks = blocksFor RunningFirstPageFooter
        let evenHeaderDistance, evenHeaderBlocks = blocksFor RunningEvenPageHeader
        let evenFooterDistance, evenFooterBlocks = blocksFor RunningEvenPageFooter
        { page with
            HeaderDistance = if headerBlocks.IsEmpty then firstHeaderDistance else headerDistance
            FooterDistance = if footerBlocks.IsEmpty then firstFooterDistance else footerDistance
            HeaderBlocks = headerBlocks
            FooterBlocks = footerBlocks
            FirstPageHeaderBlocks = firstHeaderBlocks
            FirstPageFooterBlocks = firstFooterBlocks
            EvenPageHeaderBlocks = evenHeaderBlocks
            EvenPageFooterBlocks = evenFooterBlocks }

    /// Serialize the canonical Typeset document model into the deterministic binary payload.
    let serializeWithAssets (assets: Asset list) (doc: Document.Document) : byte[] =
        if doc.PageTemplate.Header.IsSome || doc.PageTemplate.Footer.IsSome || doc.PageTemplate.FirstPageHeader.IsSome || doc.PageTemplate.FirstPageFooter.IsSome || doc.PageTemplate.EvenPageHeader.IsSome || doc.PageTemplate.EvenPageFooter.IsSome then
            invalidOp "Closure-based page-template running content cannot be serialized; use SetRunningContent elements instead."
        if not doc.PageTemplate.Overlays.IsEmpty || not doc.PageTemplate.FirstPageOverlays.IsEmpty then
            invalidOp "Page-template overlays cannot be serialized as deterministic document payloads."
        let firstTemplate = Document.Document.firstPageTemplate doc
        let geometry = firstTemplate.Geometry
        let payload: Wire.Document = {
            Version = version
            Page = pageGeometry geometry |> pageRunningContent doc.Stylesheet geometry doc
            Assets = assets |> List.map asset
            Blocks = blocksFromSections doc.Stylesheet doc
        }
        Wire.Codec.encode payload

    /// Serialize the canonical Typeset document model into the deterministic binary payload.
    let serialize (doc: Document.Document) : byte[] =
        serializeWithAssets [] doc

    /// Deserialize the deterministic binary payload into the canonical Typeset document model.
    let deserializeWithConfig (config: Rbt.Typeset.Typeset.Config) (bytes: byte[]) : Document.Document =
        bytes
        |> Wire.Codec.decode
        |> Wire.Adapter.toTypesetDocumentWithConfig config

    /// Deserialize the deterministic binary payload into the canonical Typeset document model.
    let deserialize (bytes: byte[]) : Document.Document =
        deserializeWithConfig Rbt.Typeset.Typeset.defaultConfig bytes

    /// Render serialized Typeset document bytes to PDF bytes.
    let renderPdf (config: Rbt.Typeset.Typeset.Config) (bytes: byte[]) : byte[] =
        let payload = Wire.Codec.decode bytes
        let config = Wire.FontRefs.resolveBuiltinFontRefs config payload
        Wire.Adapter.toPdfBytes config payload

module Fonts =
    type ServerFont = {
        Reference: string
        Family: string
        Weight: int
        Style: string
        DisplayName: string
        ContentType: string
        Data: byte[]
    }

    let private toServerFont (font: Wire.FontRefs.ServerFont) = {
        Reference = font.Reference
        Family = font.Family
        Weight = font.Weight
        Style = font.Style
        DisplayName = font.DisplayName
        ContentType = font.ContentType
        Data = font.Data
    }

    let referenceBytes = Wire.FontRefs.referenceBytes

    let builtinConfig = Wire.FontRefs.builtinConfig

    let tryBuiltin reference = Wire.FontRefs.tryBuiltin reference |> Option.map toServerFont

    let assetForFace = Wire.FontRefs.assetForFace

    let builtinCss = Wire.FontRefs.builtinCss
