/// Rendering for the deterministic Typeset wire document model.
namespace Typeset.Wire

open Typeset
open Typeset.Breaking
open Typeset.Document
open Typeset.Boxes
open Typeset.Pages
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
            FirstLineIndent = 0.0<pt>
            LeftIndent = toPt para.LeftIndent
            RightIndent = toPt para.RightIndent
            SpaceBefore = toPt para.SpaceBefore
            SpaceAfter = toPt para.SpaceAfter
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

    and private toCell (cell: Wire.TableCell) : Document.TableCell = {
        Content = cell.Blocks |> List.collect toElements
        ColSpan = 1
        RowSpan = 1
        Style = Some (toCellStyle cell.Style)
    }

    and private toTable (table: Wire.Table) : TableDef = {
        Columns = table.Columns |> List.map (fun column -> { Width = Fixed (toPt column.Width); Alignment = toAlignment column.Alignment })
        HeaderRows = table.HeaderRows |> List.map (List.map toCell)
        BodyRows = table.BodyRows |> List.map (List.map toCell)
        FooterRows = table.FooterRows |> List.map (List.map toCell)
        SpaceBefore = toPt table.SpaceBefore
        SpaceAfter = toPt table.SpaceAfter
    }

    let private toPageTemplate (page: Wire.Page) =
        { PageTemplate.defaults with
            Geometry = {
                Width = toPt page.Width
                Height = toPt page.Height
                MarginTop = toPt page.MarginTop
                MarginRight = toPt page.MarginRight
                MarginBottom = toPt page.MarginBottom
                MarginLeft = toPt page.MarginLeft
            }
        }

    let private defaultFonts () =
        Map.ofList [
            "Helvetica", Typeset.Typeset.FontBytes (FontResources.interRegularBytes ())
            "Helvetica-Bold", Typeset.Typeset.FontBytes (FontResources.interBoldBytes ())
            "Helvetica-Italic", Typeset.Typeset.FontBytes (FontResources.interItalicBytes ())
            "Helvetica-Oblique", Typeset.Typeset.FontBytes (FontResources.interItalicBytes ())
            "Helvetica-BoldItalic", Typeset.Typeset.FontBytes (FontResources.interBoldItalicBytes ())
            "Helvetica-BoldOblique", Typeset.Typeset.FontBytes (FontResources.interBoldItalicBytes ())
            "Inter", Typeset.Typeset.FontBytes (FontResources.interRegularBytes ())
            "Inter-Bold", Typeset.Typeset.FontBytes (FontResources.interBoldBytes ())
            "Inter-Italic", Typeset.Typeset.FontBytes (FontResources.interItalicBytes ())
            "Inter-Oblique", Typeset.Typeset.FontBytes (FontResources.interItalicBytes ())
            "Inter-BoldItalic", Typeset.Typeset.FontBytes (FontResources.interBoldItalicBytes ())
            "Inter-BoldOblique", Typeset.Typeset.FontBytes (FontResources.interBoldItalicBytes ())
        ]

    let private addAsset (config: Typeset.Typeset.Config) (asset: Wire.Asset) =
        match asset.Kind with
        | Wire.Font -> { config with Fonts = config.Fonts.Add(asset.Id, Typeset.Typeset.FontBytes asset.Data) }
        | Wire.Png
        | Wire.Jpeg ->
            match Typeset.ImageInfo.fromBytes asset.Data with
            | Some image -> { config with Images = config.Images.Add(asset.Id, image) }
            | None -> invalidOp (sprintf "Invalid image asset '%s'" asset.Id)

    let toTypesetDocument (doc: Wire.Document) : Document.Document = {
        Document.empty with
            PageTemplate = toPageTemplate doc.Page
            Elements = doc.Blocks |> List.collect toElements
    }

    let toConfig (doc: Wire.Document) : Typeset.Typeset.Config =
        (Typeset.Typeset.defaultConfig, doc.Assets)
        ||> List.fold addAsset
        |> fun config -> { config with Fonts = defaultFonts () |> Map.fold (fun fonts name source -> fonts |> Map.add name source) config.Fonts }

    let toPdfBytes (doc: Wire.Document) : byte[] =
        Typeset.Typeset.render (toConfig doc) (toTypesetDocument doc)

    let decodeToPdfBytes bytes =
        Codec.decode bytes |> toPdfBytes
