/// Layout engine
namespace Rbt.Typeset.Layout

open Rbt.Typeset
open Rbt.Typeset.Boxes
open Rbt.Typeset.Shaping
open Rbt.Typeset.Breaking
open Rbt.Typeset.Styles
open Rbt.Typeset.Pages
open Rbt.Typeset.Document

/// Generic table layout callbacks. Source-specific adapters should resolve their
/// own semantics before producing Document tables or provide callbacks with
/// generic names, not source-format concepts.
type TableLayoutPolicy = {
    ResolveColumns: float<pt> -> ColumnDef list -> float<pt> list
    CellSpan: TableCell -> int
    CellRowSpan: TableCell -> int
    CellStyle: StyleSheet -> TableCell -> TableCellStyle
    AdjustRowCells: Box list -> Box list
}

type LayoutPolicy = {
    Table: TableLayoutPolicy
}

type private TableCellPlacement = {
    StartColumn: int
    ColSpan: int
    RowSpan: int
    Box: Box
}

type private TableRowPlan = {
    Placements: TableCellPlacement list
    Height: float<pt>
}

module TableLayoutPolicy =
    let private defaultResolveColumns contentWidth (columns: ColumnDef list) =
        let count = List.length columns
        if count = 0 then
            []
        else
            // Fill columns share what fixed, percent and content columns leave.
            let resolved =
                columns |> List.map (fun col ->
                    match col.Width with
                    | Fill -> None
                    | width -> Some (Dim.resolve contentWidth (contentWidth / float count) width))
            let fills = resolved |> List.filter Option.isNone |> List.length
            let remaining = contentWidth - (resolved |> List.sumBy (Option.defaultValue 0.0<pt>))
            let fillWidth = if fills = 0 then 0.0<pt> else max 0.0<pt> (remaining / float fills)
            resolved |> List.map (Option.defaultValue fillWidth)

    let private defaultCellSpan (cell: TableCell) =
        max 1 cell.ColSpan

    let private defaultCellRowSpan (cell: TableCell) =
        max 1 cell.RowSpan

    let private defaultCellStyle stylesheet cell =
        cell.Style |> Option.defaultValue stylesheet.TableCell

    /// Grow a cell to `rowHeight`, distributing the extra space by its vertical alignment.
    let alignCellToHeight (rowHeight: float<pt>) (cellBox: Box) =
        match cellBox with
        | Box.Cell (content, bg, bt, br, bb, bl, pl, pr, verticalAlign) ->
            let contentHeight = Box.height content
            if contentHeight < rowHeight then
                match content with
                | Box.VBox (items, w, _, d) ->
                    let padding = rowHeight - contentHeight
                    let topPadding, bottomPadding =
                        match verticalAlign with
                        | CellBottom -> padding, 0.0<pt>
                        | CellMiddle -> padding / 2.0, padding / 2.0
                        | CellTop -> 0.0<pt>, padding
                    let paddedItems =
                        [ if topPadding > 0.0<pt> then VItemGlue (Glue.fixedWidth topPadding)
                          yield! items
                          if bottomPadding > 0.0<pt> then VItemGlue (Glue.fixedWidth bottomPadding) ]
                    let paddedContent = Box.VBox (paddedItems, w, rowHeight, d)
                    Box.Cell (paddedContent, bg, bt, br, bb, bl, pl, pr, verticalAlign)
                | _ -> cellBox
            else cellBox
        | _ -> cellBox

    let private defaultAdjustRowCells cellBoxes =
        let rowHeight = cellBoxes |> List.map Box.height |> List.fold max 0.0<pt>
        cellBoxes |> List.map (alignCellToHeight rowHeight)

    let defaults = {
        ResolveColumns = defaultResolveColumns
        CellSpan = defaultCellSpan
        CellRowSpan = defaultCellRowSpan
        CellStyle = defaultCellStyle
        AdjustRowCells = defaultAdjustRowCells
    }

module LayoutPolicy =
    let defaults = {
        Table = TableLayoutPolicy.defaults
    }

/// Layout context
type LayoutContext = {
    Shaper: IShaper
    Stylesheet: StyleSheet
    Policy: LayoutPolicy
    Geometry: PageGeometry
    ContentWidth: float<pt>
    LineBreakParams: LineBreakParams
    /// Optional hyphenation function
    Hyphenate: TextToItems.HyphenationFn option
    /// Hanging punctuation configuration
    HangingPunctuation: BuildLines.HangingPunctuationConfig
    /// Images with intrinsic dimensions
    Images: Map<string, ImageInfo>
}

module LayoutContext =
    let create (shaper: IShaper) (doc: Document) : LayoutContext =
        let geometry = (Document.firstPageTemplate doc).Geometry
        let contentWidth = PageSize.contentWidth geometry
        {
            Shaper = shaper
            Stylesheet = doc.Stylesheet
            Policy = LayoutPolicy.defaults
            Geometry = geometry
            ContentWidth = contentWidth
            LineBreakParams = { LineBreakParams.defaults with LineWidth = contentWidth }
            Hyphenate = None
            HangingPunctuation = BuildLines.HangingPunctuationConfig.disabled
            Images = Map.empty
        }

    let withWidth width ctx =
        { ctx with ContentWidth = width; LineBreakParams = { ctx.LineBreakParams with LineWidth = width } }

    let withGeometry (geometry: PageGeometry) (ctx: LayoutContext) =
        { ctx with Geometry = geometry } |> withWidth (PageSize.contentWidth geometry)

    let withHyphenation hyphenate ctx =
        { ctx with Hyphenate = Some hyphenate }

    let withHangingPunctuation config ctx =
        { ctx with HangingPunctuation = config }

    let enableHangingPunctuation ctx =
        { ctx with HangingPunctuation = BuildLines.HangingPunctuationConfig.defaults }

    let withImages images ctx =
        { ctx with Images = images }

    let withPolicy policy ctx =
        { ctx with Policy = policy }

/// Layout functions
module Layout =
    let private textLineHeight (ctx: LayoutContext) (style: TextStyle) =
        match style.Leading, style.LineHeightMultiplier with
        | Some leading, _ -> leading
        | None, Some multiplier ->
            let metrics = ctx.Shaper.GetMetrics style.FontName style.FontSize
            metrics.LineHeight * multiplier
        | None, None -> style.FontSize * 1.2

    let rec private materializeElementForPage pageNum totalPages element =
        let materializeSpan = function
            | TextSpan.PageNumber (_, style) -> TextSpan.Span (style, string pageNum)
            | TextSpan.PageCount (_, style) -> TextSpan.Span (style, string totalPages)
            | span -> span
        let materialize = List.map (materializeElementForPage pageNum totalPages)
        match element with
        | RichParagraph (spans, style) -> RichParagraph (spans |> List.map materializeSpan, style)
        | SetRunningContent (target, distance, content) -> SetRunningContent (target, distance, materialize content)
        | PositionedBlock positioned -> PositionedBlock { positioned with Content = materialize positioned.Content }
        | PlacedBlock (x, y, width, height, content) -> PlacedBlock (x, y, width, height, materialize content)
        | PageFootnote content -> PageFootnote (materialize content)
        | element -> element

    let private keepTogetherItems width items =
        if List.isEmpty items then []
        else
            let height = items |> List.sumBy VItem.height
            [VItemBox (Box.VBox (items, width, height, 0.0<pt>))]

    let private blankParagraphItems (ctx: LayoutContext) (style: ParagraphStyle) =
        let lineHeight = textLineHeight ctx style.Text
        let line = Box.HBox ([], ctx.ContentWidth - style.LeftIndent - style.RightIndent, lineHeight, 0.0<pt>)
        let before = if style.SpaceBefore > 0.0<pt> then [VItemGlue (Glue.fixedWidth style.SpaceBefore)] else []
        let after = if style.SpaceAfter > 0.0<pt> then [VItemGlue (Glue.fixedWidth style.SpaceAfter)] else []
        before @ [VItemBox line] @ after

    /// Convert Document.SpanStyle to Boxes.InlineStyle
    let private toInlineStyle (spanStyle: SpanStyle) : InlineStyle =
        let decoration =
            match spanStyle.Decoration with
            | TextDecoration.NoDecoration -> InlineDecoration.NoDecoration
            | TextDecoration.Underline -> InlineDecoration.Underline
            | TextDecoration.Strikethrough -> InlineDecoration.Strikethrough
            | TextDecoration.UnderlineStrikethrough -> InlineDecoration.UnderlineStrikethrough
        let baseline =
            match spanStyle.Baseline with
            | BaselineShift.Normal -> InlineBaseline.NormalBaseline
            | BaselineShift.Shift shift -> InlineBaseline.BaselineShift shift
        {
            Color = spanStyle.Color
            Background = spanStyle.Background
            Decoration = decoration
            UnderlineOffset = spanStyle.UnderlineOffset
            UnderlineThickness = spanStyle.UnderlineThickness
            StrikethroughOffset = spanStyle.StrikethroughOffset
            StrikethroughThickness = spanStyle.StrikethroughThickness
            Baseline = baseline
        }

    let private styledTextToHItems (shaper: IShaper) fontName fontSize (hyphenate: TextToItems.HyphenationFn option) inlineStyle (text: string) : HItem list =
        let styledTextBox value =
            let run = shaper.Shape value fontName fontSize
            HItemBox (Box.styledText inlineStyle run)

        let wordToHItems word =
            match hyphenate with
            | None -> [styledTextBox word]
            | Some h ->
                let breakPoints = h word
                if breakPoints.IsEmpty then [styledTextBox word]
                else
                    let mutable items = []
                    let mutable lastPos = 0
                    for breakPos in breakPoints do
                        let fragment = word.Substring(lastPos, breakPos - lastPos)
                        if fragment.Length > 0 then items <- styledTextBox fragment :: items
                        items <- HItemDiscretionary (Some (Box.styledText inlineStyle (shaper.Shape "-" fontName fontSize)), None, None) :: items
                        lastPos <- breakPos
                    let finalFragment = word.Substring(lastPos)
                    if finalFragment.Length > 0 then items <- styledTextBox finalFragment :: items
                    List.rev items

        let metrics = shaper.GetMetrics fontName fontSize
        let space = Build.spaceGlue metrics
        let words = text.Split([|' '; '\t'|], System.StringSplitOptions.RemoveEmptyEntries)
        if words.Length = 0 then
            if text.Length > 0 then [HItemGlue space] else []
        else
            let startsWithSpace = text.Length > 0 && System.Char.IsWhiteSpace(text.[0])
            let endsWithSpace = text.Length > 0 && System.Char.IsWhiteSpace(text.[text.Length - 1])
            let wordItems =
                words
                |> Array.toList
                |> List.mapi (fun i word ->
                    let items = wordToHItems word
                    if i = 0 then items else [HItemGlue space; HItemPenalty Penalty.zero] @ items)
                |> List.concat
            let withLeading = if startsWithSpace then HItemGlue space :: wordItems else wordItems
            if endsWithSpace then withLeading @ [HItemGlue space] else withLeading

    /// Convert a text span to HItems with appropriate font
    let rec private spanToHItems (shaper: IShaper) (baseFont: string) (fontSize: float<pt>) (hyphenate: TextToItems.HyphenationFn option) (span: TextSpan) : HItem list =
        match span with
        | TextSpan.Plain s ->
            if System.String.IsNullOrWhiteSpace s then []
            else
                match hyphenate with
                | Some h -> TextToItems.textToHItemsWithHyphenation shaper baseFont fontSize (Some h) s
                | None -> TextToItems.textToHItems shaper baseFont fontSize s

        | TextSpan.Bold s ->
            let fontName = baseFont + "-Bold"
            if System.String.IsNullOrWhiteSpace s then []
            else
                match hyphenate with
                | Some h -> TextToItems.textToHItemsWithHyphenation shaper fontName fontSize (Some h) s
                | None -> TextToItems.textToHItems shaper fontName fontSize s

        | TextSpan.Italic s ->
            let fontName = baseFont + "-Oblique"
            if System.String.IsNullOrWhiteSpace s then []
            else
                match hyphenate with
                | Some h -> TextToItems.textToHItemsWithHyphenation shaper fontName fontSize (Some h) s
                | None -> TextToItems.textToHItems shaper fontName fontSize s

        | TextSpan.BoldItalic s ->
            let fontName = baseFont + "-BoldOblique"
            if System.String.IsNullOrWhiteSpace s then []
            else
                match hyphenate with
                | Some h -> TextToItems.textToHItemsWithHyphenation shaper fontName fontSize (Some h) s
                | None -> TextToItems.textToHItems shaper fontName fontSize s

        | TextSpan.Styled (style, s) ->
            if System.String.IsNullOrWhiteSpace s then []
            else
                match hyphenate with
                | Some h -> TextToItems.textToHItemsWithHyphenation shaper style.FontName style.FontSize (Some h) s
                | None -> TextToItems.textToHItems shaper style.FontName style.FontSize s

        | TextSpan.Span (spanStyle, s) ->
            if System.String.IsNullOrWhiteSpace s then
                // Return space glue for whitespace-only spans
                if s.Length > 0 then
                    let metrics = shaper.GetMetrics baseFont fontSize
                    [HItemGlue (Build.spaceGlue metrics)]
                else []
            else
                // A span font override is an exact face name. Otherwise, derive
                // the face from inherited paragraph font plus span emphasis.
                let fontName =
                    match spanStyle.FontName with
                    | Some exactFace -> exactFace
                    | None ->
                        match spanStyle.Bold, spanStyle.Italic with
                        | true, true -> baseFont + "-BoldOblique"
                        | true, false -> baseFont + "-Bold"
                        | false, true -> baseFont + "-Oblique"
                        | false, false -> baseFont

                // Adjust font size for super/subscript
                let baseFontSize = spanStyle.FontSize |> Option.defaultValue fontSize
                let effectiveFontSize =
                    baseFontSize

                styledTextToHItems shaper fontName effectiveFontSize hyphenate (toInlineStyle spanStyle) s

        | TextSpan.InlineImage (name, width, height) ->
            [HItemBox (Box.image name width height)]

        | TextSpan.InlineCroppedImage (name, crop, width, height) ->
            [HItemBox (Box.croppedImage name crop width height)]

        | TextSpan.PageNumber (fallback, spanStyle)
        | TextSpan.PageCount (fallback, spanStyle) ->
            spanToHItems shaper baseFont fontSize hyphenate (TextSpan.Span (spanStyle, fallback))

    /// Get text content from a span
    let private spanText (span: TextSpan) : string =
        match span with
        | TextSpan.Plain s -> s
        | TextSpan.Bold s -> s
        | TextSpan.Italic s -> s
        | TextSpan.BoldItalic s -> s
        | TextSpan.Styled (_, s) -> s
        | TextSpan.Span (_, s) -> s
        | TextSpan.InlineImage _ -> ""
        | TextSpan.InlineCroppedImage _ -> ""
        | TextSpan.PageNumber (fallback, _) -> fallback
        | TextSpan.PageCount (fallback, _) -> fallback

    /// Check if a span has baseline shift (super/subscript)
    let private hasBaselineShift (span: TextSpan) : bool =
        match span with
        | TextSpan.Span (style, _) ->
            match style.Baseline with
            | BaselineShift.Shift shift -> shift <> 0.0<pt>
            | BaselineShift.Normal -> false
        | _ -> false

    /// Convert rich text (list of spans) to HItems
    let private richTextToHItems (shaper: IShaper) (baseFont: string) (fontSize: float<pt>) (hyphenate: TextToItems.HyphenationFn option) (spans: RichText) : HItem list =
        spans
        |> List.collect (spanToHItems shaper baseFont fontSize hyphenate)

    /// Ragged-left and centered lines: the breaker leaves non-justified lines at natural
    /// width (its fil glue only reaches the first or last line), so shift each line here.
    let private alignLines (alignment: Alignment) (width: float<pt>) (lines: Box list) =
        match alignment with
        | RaggedLeft | Centered ->
            lines |> List.map (fun line ->
                match line with
                | Box.HBox (items, w, h, d) ->
                    let natural = items |> List.sumBy HItem.width
                    let slack = width - natural
                    if slack <= 0.0<pt> then line
                    else
                        let shift = if alignment = Centered then slack / 2.0 else slack
                        Box.HBox (HItemBox (Box.Kern shift) :: items, w, h, d)
                | other -> other)
        | _ -> lines

    let layoutParagraph (ctx: LayoutContext) (style: ParagraphStyle) (text: string) : VItem list =
        if System.String.IsNullOrWhiteSpace text then blankParagraphItems ctx style
        else
            let textStyle = style.Text
            let effectiveWidth = ctx.ContentWidth - style.LeftIndent - style.RightIndent

            let items =
                match ctx.Hyphenate with
                | Some hyphenate ->
                    TextToItems.paragraphToHItemsWithHyphenation ctx.Shaper textStyle.FontName textStyle.FontSize hyphenate text
                | None ->
                    TextToItems.paragraphToHItems ctx.Shaper textStyle.FontName textStyle.FontSize text

            let items =
                if style.FirstLineIndent <> 0.0<pt> then TextToItems.withIndent style.FirstLineIndent items
                else items

            let items =
                match style.Alignment with
                | Justified -> items
                | RaggedRight -> TextToItems.withRaggedRight items
                | RaggedLeft -> TextToItems.withRaggedLeft items
                | Centered -> TextToItems.withCentered items

            let breakParams = { ctx.LineBreakParams with LineWidth = effectiveWidth; Alignment = style.Alignment }
            let result = KnuthPlass.breakParagraph breakParams items
            let lineBoxes = BuildLines.buildLinesWithHanging ctx.HangingPunctuation effectiveWidth result |> alignLines style.Alignment effectiveWidth

            let lineBoxes =
                if style.LeftIndent > 0.0<pt> then
                    lineBoxes |> List.map (fun box ->
                        match box with
                        | Box.HBox (items, w, h, d) ->
                            Box.HBox (HItemBox (Box.Kern style.LeftIndent) :: items, w + style.LeftIndent, h, d)
                        | other -> other)
                else lineBoxes

            let mutable result = []
            if style.SpaceBefore > 0.0<pt> then
                result <- VItemGlue (Glue.fixedWidth style.SpaceBefore) :: result

            for box in lineBoxes do
                let box =
                    let leading = textLineHeight ctx style.Text
                    if Box.totalHeight box < leading then
                        match box with
                        | Box.HBox (items, w, h, d) -> Box.HBox (items, w, h + (leading - Box.totalHeight box), d)
                        | other -> other
                    else box
                let box =
                    match style.BackgroundColor with
                    | Some color -> Box.cell (Some color) None None None None 0.0<pt> 0.0<pt> box
                    | None -> box
                result <- VItemBox box :: result

            if style.SpaceAfter > 0.0<pt> then
                result <- VItemGlue (Glue.fixedWidth style.SpaceAfter) :: result

            let items = List.rev result
            let items = if style.KeepTogether then keepTogetherItems ctx.ContentWidth items else items
            if style.KeepWithNext then items @ [VItemPenalty Penalty.infinity] else items

    /// Layout a rich text paragraph (with bold, italic, etc.)
    let layoutRichParagraph (ctx: LayoutContext) (style: ParagraphStyle) (spans: RichText) : VItem list =
        if spans.IsEmpty then blankParagraphItems ctx style
        else
            let textStyle = style.Text
            let effectiveWidth = ctx.ContentWidth - style.LeftIndent - style.RightIndent

            let items = richTextToHItems ctx.Shaper textStyle.FontName textStyle.FontSize ctx.Hyphenate spans

            let items =
                if style.FirstLineIndent <> 0.0<pt> then TextToItems.withIndent style.FirstLineIndent items
                else items

            let items =
                match style.Alignment with
                | Justified -> items
                | RaggedRight -> TextToItems.withRaggedRight items
                | RaggedLeft -> TextToItems.withRaggedLeft items
                | Centered -> TextToItems.withCentered items

            let breakParams = { ctx.LineBreakParams with LineWidth = effectiveWidth; Alignment = style.Alignment }
            let result = KnuthPlass.breakParagraph breakParams items
            let lineBoxes = BuildLines.buildLinesWithHanging ctx.HangingPunctuation effectiveWidth result |> alignLines style.Alignment effectiveWidth

            let lineBoxes =
                if style.LeftIndent > 0.0<pt> then
                    lineBoxes |> List.map (fun box ->
                        match box with
                        | Box.HBox (items, w, h, d) ->
                            Box.HBox (HItemBox (Box.Kern style.LeftIndent) :: items, w + style.LeftIndent, h, d)
                        | other -> other)
                else lineBoxes

            let mutable result = []
            if style.SpaceBefore > 0.0<pt> then
                result <- VItemGlue (Glue.fixedWidth style.SpaceBefore) :: result

            for box in lineBoxes do
                let box =
                    let leading = textLineHeight ctx style.Text
                    if Box.totalHeight box < leading then
                        match box with
                        | Box.HBox (items, w, h, d) -> Box.HBox (items, w, h + (leading - Box.totalHeight box), d)
                        | other -> other
                    else box
                let box =
                    match style.BackgroundColor with
                    | Some color -> Box.cell (Some color) None None None None 0.0<pt> 0.0<pt> box
                    | None -> box
                result <- VItemBox box :: result

            if style.SpaceAfter > 0.0<pt> then
                result <- VItemGlue (Glue.fixedWidth style.SpaceAfter) :: result

            let items = List.rev result
            let items = if style.KeepTogether then keepTogetherItems ctx.ContentWidth items else items
            if style.KeepWithNext then items @ [VItemPenalty Penalty.infinity] else items

    let layoutHeading (ctx: LayoutContext) (level: int) (text: string) : VItem list =
        let style =
            match level with
            | 1 -> ctx.Stylesheet.Heading1
            | 2 -> ctx.Stylesheet.Heading2
            | _ -> ctx.Stylesheet.Heading3
        layoutParagraph ctx style text

    /// Content that ends up inside a box (a cell, container, placed block, running content)
    /// never reaches the page breaker, which is what places a table's header rows. Place
    /// them inline before each table's first row instead.
    let inlineTableHeaders (items: VItem list) : VItem list =
        let mutable previousWasRow = false
        items |> List.collect (fun item ->
            match item with
            | VItemTableRow (row, headers, _) ->
                let leading = if previousWasRow then [] else headers |> List.map VItemBox
                previousWasRow <- true
                leading @ [ VItemBox row ]
            | VItemGlue _ -> [ item ]
            | other ->
                previousWasRow <- false
                [ other ])

    let rec layoutElement (ctx: LayoutContext) (element: Element) : VItem list =
        match element with
        | Paragraph (text, styleOverride) ->
            let style = styleOverride |> Option.defaultValue ctx.Stylesheet.Body
            layoutParagraph ctx style text

        | RichParagraph (spans, styleOverride) ->
            let style = styleOverride |> Option.defaultValue ctx.Stylesheet.Body
            layoutRichParagraph ctx style spans

        | Heading (level, text) ->
            layoutHeading ctx level text

        | BulletList (items, styleOverride) ->
            let listStyle = styleOverride |> Option.defaultValue ctx.Stylesheet.ListBullet
            let textStyle = listStyle.Text
            let bulletWidth = listStyle.BulletWidth
            let indent = listStyle.IndentPerLevel
            let itemWidth = ctx.ContentWidth - indent

            items |> List.collect (function
                | SimpleItem text ->
                    // Shape bullet and text
                    let bulletRun = ctx.Shaper.Shape listStyle.BulletText textStyle.FontName textStyle.FontSize
                    let bulletBox = Box.text bulletRun

                    // Layout the text as a paragraph within reduced width
                    let textItems = TextToItems.paragraphToHItems ctx.Shaper textStyle.FontName textStyle.FontSize text
                    let textItems = TextToItems.withRaggedRight textItems
                    let breakParams = { ctx.LineBreakParams with LineWidth = itemWidth - bulletWidth }
                    let result = KnuthPlass.breakParagraph breakParams textItems
                    let lineBoxes = BuildLines.buildLines (itemWidth - bulletWidth) result

                    // Build list item: indent + bullet + text lines
                    let lineItems =
                        lineBoxes |> List.mapi (fun lineIdx lineBox ->
                            let hItems =
                                if lineIdx = 0 then
                                    // First line: indent + bullet + text
                                    [ HItemBox (Box.Kern indent)
                                      HItemBox bulletBox
                                      HItemBox (Box.Kern (bulletWidth - Box.width bulletBox))
                                      HItemBox lineBox ]
                                else
                                    // Continuation: indent + bullet width space + text
                                    [ HItemBox (Box.Kern (indent + bulletWidth))
                                      HItemBox lineBox ]
                            let width = hItems |> List.sumBy HItem.width
                            let height = hItems |> List.map HItem.height |> List.fold max 0.0<pt>
                            let depth = hItems |> List.map HItem.depth |> List.fold max 0.0<pt>
                            VItemBox (Box.HBox (hItems, width, height, depth)))
                    lineItems @ [VItemGlue (Glue.fixedWidth 4.0<pt>)]
                | NestedItem elements ->
                    let nestedCtx = LayoutContext.withWidth itemWidth ctx
                    elements |> List.collect (layoutElement nestedCtx))

        | NumberedList (items, styleOverride) ->
            let listStyle = styleOverride |> Option.defaultValue ctx.Stylesheet.ListNumber
            let textStyle = listStyle.Text
            let bulletWidth = listStyle.BulletWidth
            let indent = listStyle.IndentPerLevel
            let itemWidth = ctx.ContentWidth - indent

            items |> List.mapi (fun i item ->
                match item with
                | SimpleItem text ->
                    // Shape number and text
                    let numberText = sprintf "%d." (i + 1)
                    let numberRun = ctx.Shaper.Shape numberText textStyle.FontName textStyle.FontSize
                    let numberBox = Box.text numberRun

                    // Layout the text as a paragraph within reduced width
                    let textItems = TextToItems.paragraphToHItems ctx.Shaper textStyle.FontName textStyle.FontSize text
                    let textItems = TextToItems.withRaggedRight textItems
                    let breakParams = { ctx.LineBreakParams with LineWidth = itemWidth - bulletWidth }
                    let result = KnuthPlass.breakParagraph breakParams textItems
                    let lineBoxes = BuildLines.buildLines (itemWidth - bulletWidth) result

                    // Build list item: indent + number + text lines
                    let lineItems =
                        lineBoxes |> List.mapi (fun lineIdx lineBox ->
                            let hItems =
                                if lineIdx = 0 then
                                    // First line: indent + number + text
                                    [ HItemBox (Box.Kern indent)
                                      HItemBox numberBox
                                      HItemBox (Box.Kern (bulletWidth - Box.width numberBox))
                                      HItemBox lineBox ]
                                else
                                    // Continuation: indent + number width space + text
                                    [ HItemBox (Box.Kern (indent + bulletWidth))
                                      HItemBox lineBox ]
                            let width = hItems |> List.sumBy HItem.width
                            let height = hItems |> List.map HItem.height |> List.fold max 0.0<pt>
                            let depth = hItems |> List.map HItem.depth |> List.fold max 0.0<pt>
                            VItemBox (Box.HBox (hItems, width, height, depth)))
                    lineItems @ [VItemGlue (Glue.fixedWidth 4.0<pt>)]
                | NestedItem elements ->
                    let nestedCtx = LayoutContext.withWidth itemWidth ctx
                    elements |> List.collect (layoutElement nestedCtx))
            |> List.concat

        | BlockQuote elements ->
            let nestedCtx = LayoutContext.withWidth (ctx.ContentWidth - 72.0<pt>) ctx
            elements |> List.collect (layoutElement nestedCtx)

        | CodeBlock code ->
            let style = ctx.Stylesheet.Code
            let lines = code.Split([|'\n'|])
            let mutable result = []
            for line in lines do
                let run = ctx.Shaper.Shape line style.Text.FontName style.Text.FontSize
                result <- VItemBox (Box.text run) :: result
            List.rev result

        | Table tableDef ->
            let columns = tableDef.Columns
            let numCols = List.length columns

            // Calculate column widths
            let tablePolicy = ctx.Policy.Table
            let colWidths = tablePolicy.ResolveColumns ctx.ContentWidth columns

            // Layout a single cell
            let layoutCell (colIdx: int) (cell: TableCell) : Box =
                let cellStyle = tablePolicy.CellStyle ctx.Stylesheet cell
                let cellWidth =
                    // Handle colspan
                    [colIdx .. colIdx + tablePolicy.CellSpan cell - 1]
                    |> List.sumBy (fun i -> if i < numCols then colWidths.[i] else 0.0<pt>)

                let innerWidth = cellWidth - cellStyle.PaddingLeft - cellStyle.PaddingRight

                // Layout cell content
                let cellCtx = LayoutContext.withWidth innerWidth ctx
                let contentItems =
                    cell.Content
                    |> List.collect (layoutElement cellCtx)
                    |> inlineTableHeaders

                // Build content box
                let contentHeight =
                    contentItems |> List.sumBy VItem.height

                // Create cell box with padding
                let cellItems = [
                    VItemGlue (Glue.fixedWidth cellStyle.PaddingTop)
                    yield! contentItems
                    VItemGlue (Glue.fixedWidth cellStyle.PaddingBottom)
                ]

                let totalHeight = cellStyle.PaddingTop + contentHeight + cellStyle.PaddingBottom
                let contentBox = Box.VBox (cellItems, cellWidth, totalHeight, 0.0<pt>)
                // Wrap with Cell to carry background/border style info
                let verticalAlign =
                    match cellStyle.VerticalAlign with
                    | Bottom -> CellBottom
                    | Middle -> CellMiddle
                    | Baseline
                    | Top -> CellTop
                Box.cellWithVerticalAlign verticalAlign cellStyle.BackgroundColor cellStyle.BorderTop cellStyle.BorderRight cellStyle.BorderBottom cellStyle.BorderLeft cellStyle.PaddingLeft cellStyle.PaddingRight contentBox

            let stretchCellHeight targetHeight box =
                match box with
                | Box.Cell (Box.VBox (items, w, h, d), bg, bt, br, bb, bl, pl, pr, verticalAlign) when h < targetHeight ->
                    let paddedContent = Box.VBox (items @ [VItemGlue (Glue.fixedWidth (targetHeight - h))], w, targetHeight, d)
                    Box.Cell (paddedContent, bg, bt, br, bb, bl, pl, pr, verticalAlign)
                | _ -> box

            let layoutRows (rows: TableRow list) : (Box * bool) list =
                let mutable activeColumns = Map.empty<int, int>
                let mutable plans = []

                rows
                |> List.iter (fun row ->
                    let mutable colIdx = 0
                    let mutable newSpans = Map.empty<int, int>
                    let mutable placements = []

                    let skipOccupiedColumns () =
                        while colIdx < numCols && activeColumns.ContainsKey colIdx do
                            colIdx <- colIdx + 1

                    row.Cells
                    |> List.iter (fun cell ->
                        skipOccupiedColumns ()
                        let startCol = colIdx
                        let colSpan = tablePolicy.CellSpan cell
                        let rowSpan = tablePolicy.CellRowSpan cell
                        colIdx <- colIdx + colSpan
                        let placement = { StartColumn = startCol; ColSpan = colSpan; RowSpan = rowSpan; Box = layoutCell startCol cell }
                        placements <- placements @ [placement]
                        if rowSpan > 1 then
                            for column in startCol .. startCol + colSpan - 1 do
                                newSpans <- newSpans |> Map.add column (rowSpan - 1))

                    let contentHeight =
                        placements
                        |> List.map (fun placement -> Box.height placement.Box / float placement.RowSpan)
                        |> List.fold max 0.0<pt>
                    let rowHeight = max (row.MinHeight |> Option.defaultValue 0.0<pt>) contentHeight

                    plans <- plans @ [{ Placements = placements; Height = rowHeight }]

                    let existingSpans =
                        activeColumns
                        |> Map.toList
                        |> List.choose (fun (column, remaining) -> if remaining > 1 then Some (column, remaining - 1) else None)
                        |> Map.ofList
                    activeColumns <-
                        (existingSpans, newSpans |> Map.toList)
                        ||> List.fold (fun spans (column, remaining) -> spans |> Map.add column remaining))

                let planArray = plans |> List.toArray
                let rowCount = planArray.Length

                let spansEndingAt rowIndex =
                    plans
                    |> List.mapi (fun originRow plan ->
                        plan.Placements
                        |> List.choose (fun placement ->
                            if placement.RowSpan > 1 && min (rowCount - 1) (originRow + placement.RowSpan - 1) = rowIndex then
                                let totalHeight =
                                    [originRow .. min (rowCount - 1) (originRow + placement.RowSpan - 1)]
                                    |> List.sumBy (fun index -> planArray.[index].Height)
                                Some { placement with Box = stretchCellHeight totalHeight placement.Box }
                            else None))
                    |> List.concat
                    |> List.groupBy _.StartColumn
                    |> Map.ofList

                let isOccupiedByEarlierSpan rowIndex column =
                    plans
                    |> List.mapi (fun originRow plan -> originRow, plan)
                    |> List.exists (fun (originRow, plan) ->
                        originRow < rowIndex &&
                        plan.Placements
                        |> List.exists (fun placement ->
                            let endRow = min (rowCount - 1) (originRow + placement.RowSpan - 1)
                            rowIndex <= endRow && column >= placement.StartColumn && column < placement.StartColumn + placement.ColSpan))

                planArray
                |> Array.mapi (fun rowIndex plan ->
                    let rowHeight = plan.Height
                    let regularPlacements = plan.Placements |> List.filter (fun placement -> placement.RowSpan = 1) |> List.groupBy _.StartColumn |> Map.ofList
                    let endingPlacements = spansEndingAt rowIndex
                    let mutable colIdx = 0
                    let mutable rowItems = []

                    while colIdx < numCols do
                        match endingPlacements |> Map.tryFind colIdx with
                        | Some (placement :: _) ->
                            rowItems <- rowItems @ [HItemBox placement.Box]
                            colIdx <- colIdx + placement.ColSpan
                        | _ ->
                            match regularPlacements |> Map.tryFind colIdx with
                            | Some (placement :: _) ->
                                rowItems <- rowItems @ [HItemBox placement.Box]
                                colIdx <- colIdx + placement.ColSpan
                            | _ when isOccupiedByEarlierSpan rowIndex colIdx ->
                                rowItems <- rowItems @ [HItemBox (Box.Kern colWidths.[colIdx])]
                                colIdx <- colIdx + 1
                            | _ ->
                                rowItems <- rowItems @ [HItemBox (Box.Kern colWidths.[colIdx])]
                                colIdx <- colIdx + 1

                    let cellBoxes = rowItems |> List.choose (function HItemBox (Box.Kern _) -> None | HItemBox box -> Some box | _ -> None)
                    // The policy aligns cells to the tallest cell; a row MinHeight can
                    // make the row taller still, so align to the planned height too.
                    let adjustedCells = tablePolicy.AdjustRowCells cellBoxes |> List.map (TableLayoutPolicy.alignCellToHeight rowHeight)
                    let mutable adjustedIndex = 0
                    let items =
                        rowItems
                        |> List.map (function
                            | HItemBox (Box.Kern _ as kern) -> HItemBox kern
                            | HItemBox _ ->
                                let cell = adjustedCells.[adjustedIndex]
                                adjustedIndex <- adjustedIndex + 1
                                HItemBox cell
                            | item -> item)
                    Box.HBox (items, ctx.ContentWidth, rowHeight, 0.0<pt>), rows.[rowIndex].CanSplit)
                |> Array.toList

            // Layout all rows
            let headerRows = tableDef.HeaderRows |> layoutRows
            let bodyRows = tableDef.BodyRows |> layoutRows
            let footerRows = tableDef.FooterRows |> layoutRows
            let headerBoxes = headerRows |> List.map fst

            // Body and footer rows carry header references; the page breaker places
            // headers with the first row and repeats them on continuation pages.
            let bodyItems = bodyRows |> List.map (fun (rowBox, canSplit) -> VItemTableRow (rowBox, headerBoxes, canSplit))
            let footerItems = footerRows |> List.map (fun (rowBox, canSplit) -> VItemTableRow (rowBox, headerBoxes, canSplit))

            let result = bodyItems @ footerItems

            // Add spacing before/after table
            [VItemGlue (Glue.fixedWidth tableDef.SpaceBefore)]
            @ result
            @ [VItemGlue (Glue.fixedWidth tableDef.SpaceAfter)]

        | Image (name, width, _) ->
            match ctx.Images.TryFind name with
            | Some imgInfo ->
                // Use actual image dimensions
                match width with
                | Dim.Content ->
                    // Use intrinsic size (pixels to points at 72 DPI)
                    let w = float imgInfo.PixelWidth * 1.0<pt>
                    let h = float imgInfo.PixelHeight * 1.0<pt>
                    // Clamp to content width if too large
                    if w > ctx.ContentWidth then
                        let (w', h') = ImageInfo.withWidth ctx.ContentWidth imgInfo
                        [VItemBox (Box.image name w' h')]
                    else
                        [VItemBox (Box.image name w h)]
                | _ ->
                    // Fixed/percent/fill width - calculate height from aspect ratio
                    let w = Dim.resolve ctx.ContentWidth 100.0<pt> width
                    let (_, h) = ImageInfo.withWidth w imgInfo
                    [VItemBox (Box.image name w h)]
            | None ->
                // Fallback for unknown images
                let w = Dim.resolve ctx.ContentWidth 100.0<pt> width
                let h = w * 0.75  // Default aspect ratio
                [VItemBox (Box.image name w h)]

        | PageBreak ->
            [VItemPenalty Penalty.negInfinity]

        | VerticalSpace amount ->
            [VItemGlue (Glue.fixedWidth amount)]

        | HorizontalRule thickness ->
            [VItemGlue (Glue.fixedWidth 6.0<pt>)
             VItemBox (Box.hrule ctx.ContentWidth thickness)
             VItemGlue (Glue.fixedWidth 6.0<pt>)]

        | Styled (style, elements) ->
            let styledCtx = { ctx with Stylesheet = { ctx.Stylesheet with Body = style } }
            elements |> List.collect (layoutElement styledCtx)

        | Columns (config, elements) ->
            layoutColumns ctx config elements

        | Raw boxes ->
            boxes |> List.map VItemBox

        | Flex (config, items) ->
            layoutFlex ctx config items

        | DropCapParagraph (text, lines, styleOverride) ->
            layoutDropCap ctx (styleOverride |> Option.defaultValue ctx.Stylesheet.Body) text lines

        | MarginNote (content, side) ->
            // Layout margin note content at margin width
            let geometry = ctx.Stylesheet.Body.Text.FontSize * 1.0  // Dummy, we'll use actual margin
            let marginWidth = 60.0<pt>  // Typical margin note width
            let marginCtx = LayoutContext.withWidth marginWidth ctx

            // Layout content and combine into a single VBox
            let contentItems = layoutElement marginCtx content
            let contentHeight = contentItems |> List.sumBy VItem.height
            let contentBox = Box.VBox (contentItems, marginWidth, contentHeight, 0.0<pt>)

            // Convert Document.MarginSide to Boxes.MarginSide
            let boxesSide =
                match side with
                | Document.LeftMargin -> Boxes.LeftMargin
                | Document.RightMargin -> Boxes.RightMargin

            [VItemMarginNote (contentBox, boxesSide)]

        | Float (content, position) ->
            // Layout float content
            let floatItems = content |> List.collect (layoutElement ctx)
            let floatHeight = floatItems |> List.sumBy VItem.height
            let floatBox = Box.VBox (floatItems, ctx.ContentWidth, floatHeight, 0.0<pt>)
            // Convert Document.FloatPosition to Boxes.FloatPosition
            let boxesPosition =
                match position with
                | Document.FloatTop -> Boxes.FloatTop
                | Document.FloatBottom -> Boxes.FloatBottom
            [VItemFloat (floatBox, boxesPosition)]

        | Wrap (boxElement, side, content) ->
            layoutWrap ctx boxElement side content

        | Container (content, style) ->
            // Layout content with reduced width for padding
            let innerWidth = ctx.ContentWidth - style.Padding.Left - style.Padding.Right
            let innerCtx = LayoutContext.withWidth innerWidth ctx
            let contentItems = content |> List.collect (layoutElement innerCtx) |> inlineTableHeaders
            let contentHeight = contentItems |> List.sumBy VItem.height

            // Build content VBox
            let contentVBox = Box.VBox (contentItems, innerWidth, contentHeight, 0.0<pt>)

            // Wrap in HBox with padding
            let paddedContent =
                let items = [
                    if style.Padding.Left > 0.0<pt> then HItemBox (Box.Kern style.Padding.Left)
                    HItemBox contentVBox
                    if style.Padding.Right > 0.0<pt> then HItemBox (Box.Kern style.Padding.Right)
                ]
                let width = ctx.ContentWidth
                Box.HBox (items, width, contentHeight, 0.0<pt>)

            // Add vertical padding
            let fullHeight = style.Padding.Top + contentHeight + style.Padding.Bottom
            let paddedItems = [
                if style.Padding.Top > 0.0<pt> then VItemGlue (Glue.fixedWidth style.Padding.Top)
                VItemBox paddedContent
                if style.Padding.Bottom > 0.0<pt> then VItemGlue (Glue.fixedWidth style.Padding.Bottom)
            ]
            let paddedVBox = Box.VBox (paddedItems, ctx.ContentWidth, fullHeight, 0.0<pt>)

            // Wrap in Cell for border/background rendering
            let borderTop = ContainerStyle.effectiveBorderTop style
            let borderRight = ContainerStyle.effectiveBorderRight style
            let borderBottom = ContainerStyle.effectiveBorderBottom style
            let borderLeft = ContainerStyle.effectiveBorderLeft style

            let containerBox = Box.cell style.Background borderTop borderRight borderBottom borderLeft 0.0<pt> 0.0<pt> paddedVBox
            [VItemBox containerBox]

        | ResetPageNumber newNumber ->
            [VItemResetPageNumber newNumber]

        | SetPageFormat format ->
            [VItemSetPageFormat format]

        | SetRunningContent (target, distance, content) ->
            if List.isEmpty content then
                [VItemSetRunningContent (target, None, distance)]
            else
                let build pageNum totalPages =
                    let contentItems = content |> List.map (materializeElementForPage pageNum totalPages) |> List.collect (layoutElement ctx)
                    let contentHeight = contentItems |> List.sumBy VItem.height
                    Box.VBox (contentItems, ctx.ContentWidth, contentHeight, 0.0<pt>)
                let contentItems = content |> List.map (materializeElementForPage 1 1) |> List.collect (layoutElement ctx)
                let contentHeight = contentItems |> List.sumBy VItem.height
                [VItemSetRunningContentDynamic (target, contentHeight, build, distance)]

        | PositionedBlock positioned ->
            let x =
                match positioned.Reference with
                | Page -> positioned.OffsetX
                | ContentBox -> ctx.Geometry.MarginLeft + positioned.OffsetX
            let top =
                match positioned.Reference with
                | Page -> positioned.OffsetY
                | ContentBox -> ctx.Geometry.MarginTop + positioned.OffsetY
            let y = ctx.Geometry.Height - top - positioned.Height
            let placedCtx = LayoutContext.withWidth positioned.Width ctx
            let contentItems = positioned.Content |> List.collect (layoutElement placedCtx) |> inlineTableHeaders
            let contentHeight = contentItems |> List.sumBy VItem.height
            let contentBox = Box.VBox (contentItems, positioned.Width, min positioned.Height contentHeight, 0.0<pt>)
            let placed = VItemPlaced (contentBox, x, y, positioned.ZIndex)
            match positioned.Flow with
            | Overlay
            | BehindFlow -> [placed]
            | ExcludeFlow (_, margin) ->
                let reserve = margin.Top + positioned.Height + margin.Bottom
                if reserve > 0.0<pt> then [placed; VItemGlue (Glue.fixedWidth reserve)] else [placed]

        | PlacedBlock (x, y, width, height, content) ->
            let placedCtx = LayoutContext.withWidth width ctx
            let contentItems = content |> List.collect (layoutElement placedCtx) |> inlineTableHeaders
            let contentHeight = contentItems |> List.sumBy VItem.height
            let contentBox = Box.VBox (contentItems, width, min height contentHeight, 0.0<pt>)
            [VItemPlaced (contentBox, x, y, None)]

        | PageFootnote content ->
            let contentItems = content |> List.collect (layoutElement ctx)
            let contentHeight = contentItems |> List.sumBy VItem.height
            let contentBox = Box.VBox (contentItems, ctx.ContentWidth, contentHeight, 0.0<pt>)
            [VItemPageFootnote contentBox]

        | DrawingBlock (width, height, commands) ->
            // A fixed-size block: commands are box-local (origin bottom-left, y up).
            // Labels are shaped here, where the shaper is.
            let resolve command =
                match command with
                | Drawing.DrawCommand.DrawLabel label ->
                    let run = ctx.Shaper.Shape label.Text label.FontName label.FontSize
                    let x =
                        match label.Anchor with
                        | Drawing.AnchorStart -> label.X
                        | Drawing.AnchorMiddle -> label.X - run.TotalAdvance / 2.0
                        | Drawing.AnchorEnd -> label.X - run.TotalAdvance
                    Drawing.DrawCommand.DrawText (run, { InlineStyle.none with Color = Some label.Color }, x, label.Baseline)
                | other -> other
            [VItemBox (Box.Content (Content.Drawing (commands |> List.map resolve), width, height, 0.0<pt>))]

    /// Layout text that wraps around a box
    and layoutWrap (ctx: LayoutContext) (boxElement: Element) (side: WrapSide) (content: Element list) : VItem list =
        // Layout the wrapped box first to get its size
        let boxItems = layoutElement ctx boxElement
        let boxHeight = boxItems |> List.sumBy VItem.height
        let boxWidth = boxItems |> List.map VItem.width |> List.fold max 0.0<pt>
        // Use a fixed portion of width if box is tiny or zero
        let effectiveBoxWidth = max boxWidth (ctx.ContentWidth * 0.25) + 12.0<pt>  // Add padding
        let wrapBox = Box.VBox (boxItems, effectiveBoxWidth, boxHeight, 0.0<pt>)

        // Layout content at reduced width
        let reducedWidth = ctx.ContentWidth - effectiveBoxWidth
        let reducedCtx = LayoutContext.withWidth reducedWidth ctx
        let contentItems = content |> List.collect (layoutElement reducedCtx)
        let contentHeight = contentItems |> List.sumBy VItem.height

        // Split content into items that wrap and items that don't
        let mutable heightSoFar = 0.0<pt>
        let mutable wrapItems = []
        let mutable afterWrapItems = []
        let mutable pastWrapBox = false

        for item in contentItems do
            let itemHeight = VItem.height item
            if not pastWrapBox then
                wrapItems <- wrapItems @ [item]
                heightSoFar <- heightSoFar + itemHeight
                if heightSoFar >= boxHeight then
                    pastWrapBox <- true
            else
                afterWrapItems <- afterWrapItems @ [item]

        // Build the wrapped section: box on one side, content on the other
        let wrapSectionHeight = heightSoFar
        let wrapContentVBox = Box.VBox (wrapItems, reducedWidth, wrapSectionHeight, 0.0<pt>)

        // Create the combined HBox with box and content side by side
        let hItems =
            match side with
            | WrapLeft ->
                // Box on left, content on right
                [HItemBox wrapBox; HItemBox wrapContentVBox]
            | WrapRight ->
                // Content on left, box on right
                [HItemBox wrapContentVBox; HItemBox wrapBox]

        let combinedWidth = effectiveBoxWidth + reducedWidth
        let combinedHeight = max boxHeight wrapSectionHeight
        let combinedBox = Box.HBox (hItems, combinedWidth, combinedHeight, 0.0<pt>)

        // Return the combined wrap section, then remaining items at full width
        // For items after the wrap, we need to re-layout at full width
        let afterWrapVItems =
            if afterWrapItems.IsEmpty then []
            else afterWrapItems  // These are already laid out, just use them

        [VItemBox combinedBox] @ afterWrapVItems

    /// Layout drop cap paragraph
    and layoutDropCap (ctx: LayoutContext) (style: ParagraphStyle) (text: string) (dropLines: int) : VItem list =
        if System.String.IsNullOrWhiteSpace text then []
        else
            let textStyle = style.Text
            let effectiveWidth = ctx.ContentWidth - style.LeftIndent - style.RightIndent

            // Extract first character and rest of text
            let firstChar = text.[0].ToString()
            let restText = if text.Length > 1 then text.Substring(1) else ""

            // Get body text metrics for line height calculation
            let metrics = ctx.Shaper.GetMetrics textStyle.FontName textStyle.FontSize
            let lineHeight = metrics.Ascender + metrics.Descender

            // Calculate drop cap size to span N lines
            // The drop cap should have its top at line 1's cap height and
            // its baseline at line N's baseline
            // Total height from line 1 top to line N baseline ≈ (N-1) * lineHeight + ascender
            let dropCapTargetHeight = lineHeight * float (dropLines - 1) + metrics.Ascender
            // Font ascender is typically ~75% of em size, so scale accordingly
            let dropCapSize = dropCapTargetHeight / 0.75

            // Shape the drop cap
            let dropCapRun = ctx.Shaper.Shape firstChar textStyle.FontName dropCapSize
            let dropCapWidth = dropCapRun.TotalAdvance + 6.0<pt>  // Add padding

            // Layout first lines at reduced width
            let reducedWidth = effectiveWidth - dropCapWidth
            let reducedItems =
                match ctx.Hyphenate with
                | Some hyphenate ->
                    TextToItems.paragraphToHItemsWithHyphenation ctx.Shaper textStyle.FontName textStyle.FontSize hyphenate restText
                | None ->
                    TextToItems.paragraphToHItems ctx.Shaper textStyle.FontName textStyle.FontSize restText

            let reducedItems =
                match style.Alignment with
                | Justified -> reducedItems
                | RaggedRight -> TextToItems.withRaggedRight reducedItems
                | RaggedLeft -> TextToItems.withRaggedLeft reducedItems
                | Centered -> TextToItems.withCentered reducedItems

            let reducedBreakParams = { ctx.LineBreakParams with LineWidth = reducedWidth; Alignment = style.Alignment }
            let reducedResult = KnuthPlass.breakParagraph reducedBreakParams reducedItems
            let reducedLineBoxes = BuildLines.buildLines reducedWidth reducedResult

            // Split into lines that wrap around drop cap and lines that don't
            let (dropCapLines, remainingLines) =
                if reducedLineBoxes.Length <= dropLines then
                    (reducedLineBoxes, [])
                else
                    (List.take dropLines reducedLineBoxes, List.skip dropLines reducedLineBoxes)

            // Build the drop cap section as a combined unit
            // The key insight: we create a VBox of indented lines alongside the drop cap,
            // then wrap them in an HBox. The drop cap baseline aligns with the last line.
            let dropCapLinesVItems = dropCapLines |> List.map VItemBox
            let linesHeight = dropCapLines |> List.sumBy Box.totalHeight
            let linesVBox = Box.VBox (dropCapLinesVItems, reducedWidth, linesHeight, 0.0<pt>)

            // Create drop cap box with adjusted dimensions for proper baseline alignment
            // The drop cap's baseline should align with the last line's baseline
            // In an HBox, all items share the same baseline y. For a VBox, y is the bottom.
            // The last line's baseline is at y + lastLineDepth from the VBox bottom.
            // So we need the drop cap baseline to be at y + lastLineDepth.
            // We achieve this by giving the drop cap a "depth" equal to lastLineDepth.
            let lastLineDepth = if dropCapLines.IsEmpty then 0.0<pt> else Box.depth (List.last dropCapLines)

            // Create adjusted drop cap: same visual content, but height = linesHeight - lastLineDepth
            // and depth = lastLineDepth. This aligns the baseline correctly.
            let adjustedDropCapBox =
                Box.Content (Content.Text dropCapRun, dropCapRun.TotalAdvance, linesHeight - lastLineDepth, lastLineDepth)

            // Build combined HBox
            let hItems =
                if style.LeftIndent > 0.0<pt> then
                    [ HItemBox (Box.Kern style.LeftIndent)
                      HItemBox adjustedDropCapBox
                      HItemBox (Box.Kern (dropCapWidth - dropCapRun.TotalAdvance))
                      HItemBox linesVBox ]
                else
                    [ HItemBox adjustedDropCapBox
                      HItemBox (Box.Kern (dropCapWidth - dropCapRun.TotalAdvance))
                      HItemBox linesVBox ]

            let combinedWidth = effectiveWidth
            let combinedHeight = linesHeight - lastLineDepth
            let combinedDepth = lastLineDepth
            let dropCapSection = [VItemBox (Box.HBox (hItems, combinedWidth, combinedHeight, combinedDepth))]

            // Build remaining lines at full width
            let remainingSection =
                remainingLines |> List.map (fun lineBox ->
                    if style.LeftIndent > 0.0<pt> then
                        let hItems = [ HItemBox (Box.Kern style.LeftIndent); HItemBox lineBox ]
                        let width = hItems |> List.sumBy HItem.width
                        let height = HItem.height (HItemBox lineBox)
                        let depth = HItem.depth (HItemBox lineBox)
                        VItemBox (Box.HBox (hItems, width, height, depth))
                    else
                        VItemBox lineBox)

            // Combine all sections
            let mutable result = []
            if style.SpaceBefore > 0.0<pt> then
                result <- VItemGlue (Glue.fixedWidth style.SpaceBefore) :: result

            result <- result @ dropCapSection @ remainingSection

            if style.SpaceAfter > 0.0<pt> then
                result <- result @ [VItemGlue (Glue.fixedWidth style.SpaceAfter)]

            result

    /// Layout flex container
    and layoutFlex (ctx: LayoutContext) (config: FlexConfig) (items: FlexItem list) : VItem list =
        if items.IsEmpty then []
        else
            match config.Direction with
            | FlexDirection.Row ->
                // For row layout, we need to calculate widths first, then layout content
                let numItems = List.length items
                let totalGaps = config.Gap * float (numItems - 1)

                // Helper to get natural content width of a box (actual content, not container width)
                let rec getContentWidth (box: Box) =
                    match box with
                    | Box.HBox (items, _, _, _) ->
                        items |> List.sumBy (function
                            | HItemBox b -> getContentWidth b
                            | HItemGlue g -> g.Width
                            | HItemPenalty _ -> 0.0<pt>
                            | HItemDiscretionary (_, _, Some nb) -> getContentWidth nb
                            | HItemDiscretionary _ -> 0.0<pt>)
                    | Box.VBox (items, w, _, _) ->
                        items |> List.map (function
                            | VItemBox b -> getContentWidth b
                            | _ -> 0.0<pt>)
                        |> List.fold max 0.0<pt>
                    | Box.Content (_, w, _, _) -> w
                    | Box.Kern w -> w
                    | Box.Cell (content, _, _, _, _, _, _, _, _) -> getContentWidth content
                    | Box.Rotated _ as rotated -> Box.width rotated  // Use rotated bounding box width

                // First pass: calculate basis sizes (some may need measuring)
                let basisSizes =
                    items |> List.map (fun item ->
                        match item.Basis with
                        | Dim.Fixed f -> (item, f, false)  // Fixed size, no measure needed
                        | Dim.Percent p -> (item, ctx.ContentWidth * float p, false)
                        | Dim.Content | Dim.Fill ->
                            // Need to measure - layout with large width to get natural size
                            let measureCtx = LayoutContext.withWidth 10000.0<pt> ctx
                            let vItems = layoutElement measureCtx item.Content
                            // Get actual content width, not container width
                            let naturalWidth =
                                vItems
                                |> List.map (function VItemBox b -> getContentWidth b | _ -> 0.0<pt>)
                                |> List.fold max 0.0<pt>
                            (item, naturalWidth, true))

                // Sum of all basis sizes
                let totalBasis = basisSizes |> List.sumBy (fun (_, basis, _) -> basis)

                // Remaining space after basis + gaps
                let remainingSpace = ctx.ContentWidth - totalBasis - totalGaps

                // Distribute remaining space
                let finalWidths =
                    if remainingSpace > 0.0<pt> then
                        // Distribute to growers
                        let totalGrow = basisSizes |> List.sumBy (fun (item, _, _) -> item.Grow)
                        if totalGrow > 0.0 then
                            basisSizes |> List.map (fun (item, basis, _) ->
                                let extra = remainingSpace * (item.Grow / totalGrow)
                                (item, basis + extra))
                        else
                            basisSizes |> List.map (fun (item, basis, _) -> (item, basis))
                    elif remainingSpace < 0.0<pt> then
                        // Shrink
                        let totalShrink = basisSizes |> List.sumBy (fun (item, _, _) -> item.Shrink)
                        if totalShrink > 0.0 then
                            let shrinkAmount = abs remainingSpace
                            basisSizes |> List.map (fun (item, basis, _) ->
                                let reduction = shrinkAmount * (item.Shrink / totalShrink)
                                (item, max 0.0<pt> (basis - reduction)))
                        else
                            basisSizes |> List.map (fun (item, basis, _) -> (item, basis))
                    else
                        basisSizes |> List.map (fun (item, basis, _) -> (item, basis))

                // Now layout each item with its final width
                let layoutItems =
                    finalWidths |> List.map (fun (item, width) ->
                        let itemCtx = LayoutContext.withWidth width ctx
                        let vItems = layoutElement itemCtx item.Content
                        let height = vItems |> List.sumBy VItem.height
                        let box = Box.VBox (vItems, width, height, 0.0<pt>)
                        (box, width, height))

                // Calculate cross axis max size (height for row layout)
                let maxHeight = layoutItems |> List.map (fun (_, _, h) -> h) |> List.fold max 0.0<pt>

                // Calculate main axis positions based on justify
                let totalUsedWidth = layoutItems |> List.sumBy (fun (_, w, _) -> w)
                let usedSpace = totalUsedWidth + totalGaps
                let freeSpace = max 0.0<pt> (ctx.ContentWidth - usedSpace)

                let (startOffset, itemSpacing) =
                    match config.Justify with
                    | JustifyStart -> (0.0<pt>, 0.0<pt>)
                    | JustifyEnd -> (freeSpace, 0.0<pt>)
                    | JustifyCenter -> (freeSpace / 2.0, 0.0<pt>)
                    | SpaceBetween ->
                        if numItems > 1 then (0.0<pt>, freeSpace / float (numItems - 1))
                        else (0.0<pt>, 0.0<pt>)
                    | SpaceAround ->
                        let space = freeSpace / float numItems
                        (space / 2.0, space)
                    | SpaceEvenly ->
                        let space = freeSpace / float (numItems + 1)
                        (space, space)

                // Build HBox with all items
                let hItems =
                    layoutItems |> List.mapi (fun i (box, width, height) ->
                        if i = 0 then
                            if startOffset > 0.0<pt> then
                                [ HItemBox (Box.Kern startOffset); HItemBox box ]
                            else
                                [ HItemBox box ]
                        else
                            [ HItemBox (Box.Kern (config.Gap + itemSpacing)); HItemBox box ])
                    |> List.concat

                let rowBox = Box.HBox (hItems, ctx.ContentWidth, maxHeight, 0.0<pt>)
                [VItemBox rowBox]

            | FlexDirection.Column ->
                // Column layout: layout each item at full width, stack vertically
                let layoutItems =
                    items |> List.map (fun item ->
                        let vItems = layoutElement ctx item.Content
                        let height = vItems |> List.sumBy VItem.height
                        (vItems, height, item))

                let numItems = List.length items
                let totalGaps = config.Gap * float (numItems - 1)
                let totalHeight = layoutItems |> List.sumBy (fun (_, h, _) -> h)

                // For column layout, justify affects vertical spacing
                // (Limited implementation - just add gaps)
                let mutable result = []
                for i, (vItems, height, item) in layoutItems |> List.indexed do
                    if i > 0 then
                        result <- VItemGlue (Glue.fixedWidth config.Gap) :: result
                    for vItem in vItems do
                        result <- vItem :: result
                List.rev result

    /// Layout multi-column content
    and layoutColumns (ctx: LayoutContext) (config: ColumnConfig) (elements: Element list) : VItem list =
        let numCols = config.Count
        let totalGaps = float (numCols - 1) * config.Gap
        let columnWidth = (ctx.ContentWidth - totalGaps) / float numCols

        // Layout content with column width
        let columnCtx = LayoutContext.withWidth columnWidth ctx
        let allItems = elements |> List.collect (layoutElement columnCtx)

        // Calculate total content height
        let totalHeight = allItems |> List.sumBy VItem.height

        // Target height per column (balanced)
        let targetColumnHeight = totalHeight / float numCols

        // Break items into columns
        let rec breakIntoColumns (items: VItem list) (currentCol: VItem list) (currentHeight: float<pt>) (cols: VItem list list) : VItem list list =
            match items with
            | [] ->
                if currentCol.IsEmpty then List.rev cols
                else List.rev ((List.rev currentCol) :: cols)
            | item :: rest ->
                let itemHeight = VItem.height item
                let wouldExceed = currentHeight + itemHeight > targetColumnHeight * 1.1 // Allow 10% overflow
                let isLastColumn = List.length cols >= numCols - 1

                if wouldExceed && not isLastColumn && not currentCol.IsEmpty then
                    // Start new column
                    breakIntoColumns items [] 0.0<pt> ((List.rev currentCol) :: cols)
                else
                    // Add to current column
                    breakIntoColumns rest (item :: currentCol) (currentHeight + itemHeight) cols

        let columnItems = breakIntoColumns allItems [] 0.0<pt> []

        // Ensure we have the right number of columns (pad with empty if needed)
        let paddedColumns =
            if columnItems.Length < numCols then
                columnItems @ List.replicate (numCols - columnItems.Length) []
            else
                columnItems |> List.take numCols

        // Calculate max column height for the row
        let maxHeight =
            paddedColumns
            |> List.map (List.sumBy VItem.height)
            |> List.fold max 0.0<pt>

        // Build each column as a VBox
        let columnBoxes =
            paddedColumns |> List.map (fun items ->
                let height = items |> List.sumBy VItem.height
                Box.VBox (items, columnWidth, height, 0.0<pt>))

        // Build HBox with columns and gaps/rules
        let hItems =
            columnBoxes
            |> List.mapi (fun i colBox ->
                if i = 0 then
                    [HItemBox colBox]
                else
                    match config.Rule with
                    | Some thickness ->
                        let halfGap = config.Gap / 2.0
                        [ HItemBox (Box.Kern halfGap)
                          HItemBox (Box.vrule thickness maxHeight)
                          HItemBox (Box.Kern halfGap)
                          HItemBox colBox ]
                    | None ->
                        [ HItemBox (Box.Kern config.Gap)
                          HItemBox colBox ])
            |> List.concat

        let rowBox = Box.HBox (hItems, ctx.ContentWidth, maxHeight, 0.0<pt>)
        [VItemBox rowBox]

    let private geometryItem (geometry: PageGeometry) =
        VItemSetPageGeometry (geometry.Width, geometry.Height, geometry.MarginTop, geometry.MarginBottom, geometry.MarginLeft, geometry.MarginRight)

    let private runningContentItems ctx (content: RunningContentDefinition list) =
        content
        |> List.collect (fun item -> layoutElement ctx (SetRunningContent (item.Target, item.Distance, item.Content)))

    let layoutSectionedDocumentWithContext doc (ctx: LayoutContext) : VItem list =
        match Document.effectiveSections doc with
        | [] -> []
        | first :: rest ->
            let mutable previousTemplate = first.PageTemplate
            let firstCtx = LayoutContext.withGeometry first.PageTemplate.Geometry ctx
            let mutable items = first.Elements |> List.collect (layoutElement firstCtx)
            for section in rest do
                let sectionCtx = LayoutContext.withGeometry section.PageTemplate.Geometry ctx
                let controls =
                    [VItemPenalty { Value = -infinity; Flagged = false }]
                    @ (if previousTemplate.Geometry <> section.PageTemplate.Geometry then [geometryItem section.PageTemplate.Geometry] else [])
                    @ (section.PageNumberStart |> Option.map VItemResetPageNumber |> Option.toList)
                    @ runningContentItems sectionCtx section.InitialRunningContent
                items <- items @ controls @ (section.Elements |> List.collect (layoutElement sectionCtx))
                previousTemplate <- section.PageTemplate
            items

    let layoutSectionedDocument doc layoutOne : VItem list =
        match Document.effectiveSections doc with
        | [] -> []
        | first :: rest ->
            let mutable previousTemplate = first.PageTemplate
            let mutable items = first.Elements |> List.collect layoutOne
            for section in rest do
                let controls =
                    [VItemPenalty { Value = -infinity; Flagged = false }]
                    @ (if previousTemplate.Geometry <> section.PageTemplate.Geometry then [geometryItem section.PageTemplate.Geometry] else [])
                    @ (section.PageNumberStart |> Option.map VItemResetPageNumber |> Option.toList)
                items <- items @ controls @ (section.Elements |> List.collect layoutOne)
                previousTemplate <- section.PageTemplate
            items

    let layoutDocument (shaper: IShaper) (doc: Document) : VItem list =
        let ctx = LayoutContext.create shaper doc
        layoutSectionedDocumentWithContext doc ctx

    let layoutDocumentWithPolicy (policy: LayoutPolicy) (shaper: IShaper) (doc: Document) : VItem list =
        let ctx =
            LayoutContext.create shaper doc
            |> LayoutContext.withPolicy policy
        layoutSectionedDocumentWithContext doc ctx

    let layoutDocumentWithHyphenation (shaper: IShaper) (hyphenate: TextToItems.HyphenationFn) (doc: Document) : VItem list =
        let ctx =
            LayoutContext.create shaper doc
            |> LayoutContext.withHyphenation hyphenate
        layoutSectionedDocumentWithContext doc ctx
