/// High-level document DSL for typesetting
namespace Rbt.Typeset.Document

open Rbt.Typeset
open Rbt.Typeset.Styles
open Rbt.Typeset.Pages

/// A list item (can be simple text or nested elements)
type ListItem =
    | SimpleItem of string
    | NestedItem of Element list

/// Column definition for tables
and ColumnDef = {
    /// Column width
    Width: Dim
    /// Default alignment for this column
    Alignment: Breaking.Alignment
}

/// Table cell
and TableCell = {
    /// Cell content
    Content: Element list
    /// Column span
    ColSpan: int
    /// Row span
    RowSpan: int
    /// Optional style override
    Style: TableCellStyle option
}

/// Table row
and TableRow = {
    Cells: TableCell list
    MinHeight: float<pt> option
    CanSplit: bool
}

/// Table definition
and TableDef = {
    /// Column definitions
    Columns: ColumnDef list
    /// Header rows
    HeaderRows: TableRow list
    /// Body rows
    BodyRows: TableRow list
    /// Footer rows
    FooterRows: TableRow list
    /// Space before the table
    SpaceBefore: float<pt>
    /// Space after the table
    SpaceAfter: float<pt>
}

/// Column layout configuration
and ColumnConfig = {
    /// Number of columns
    Count: int
    /// Gap between columns
    Gap: float<pt>
    /// Optional rule between columns (thickness)
    Rule: float<pt> option
}

/// Flex layout direction
and FlexDirection =
    | Row
    | Column

/// Main axis justification
and FlexJustify =
    | JustifyStart
    | JustifyEnd
    | JustifyCenter
    | SpaceBetween
    | SpaceAround
    | SpaceEvenly

/// Cross axis alignment
and FlexAlign =
    | AlignStart
    | AlignEnd
    | AlignCenter
    | AlignStretch

/// A flex item with its sizing properties
and FlexItem = {
    /// Content element
    Content: Element
    /// Flex grow factor (0 = fixed size)
    Grow: float
    /// Flex shrink factor
    Shrink: float
    /// Initial size (Auto uses content size, Fixed/Percent for explicit)
    Basis: Dim
}

/// Flex container configuration
and FlexConfig = {
    /// Layout direction (row or column)
    Direction: FlexDirection
    /// Main axis justification
    Justify: FlexJustify
    /// Cross axis alignment
    Align: FlexAlign
    /// Gap between items
    Gap: float<pt>
}

/// Reference box for positioned content.
and PlacementReference =
    /// Offset from the physical page top-left.
    | Page
    /// Offset from the content box top-left inside page margins.
    | ContentBox

/// Generic flow behavior for positioned content.
and FlowBehavior =
    /// Paint over normal flow without reserving space.
    | Overlay
    /// Paint behind normal flow without reserving space.
    | BehindFlow
    /// Exclude normal flow around the positioned rectangle.
    | ExcludeFlow of side: WrapSide * margin: Padding

/// Authoring-level positioned content with generic layout intent.
and PositionedContent = {
    Content: Element list
    Reference: PlacementReference
    OffsetX: float<pt>
    OffsetY: float<pt>
    Width: float<pt>
    Height: float<pt>
    Flow: FlowBehavior
    ZIndex: int option
}

/// Text decoration (underline, strikethrough)
and TextDecoration =
    | NoDecoration
    | Underline
    | Strikethrough
    | UnderlineStrikethrough

/// Baseline shift for super/subscript
and BaselineShift =
    | Normal
    | Shift of float<pt>

/// Flexible span style for combining multiple attributes
and SpanStyle = {
    /// Optional font family override (None = inherit paragraph font)
    FontName: string option
    /// Optional font size override (None = inherit paragraph size)
    FontSize: float<pt> option
    /// Bold text
    Bold: bool
    /// Italic text
    Italic: bool
    /// Text color (None = inherit)
    Color: Color option
    /// Background highlight color
    Background: Color option
    /// Text decoration
    Decoration: TextDecoration
    /// Offset from baseline for underline. None uses renderer defaults.
    UnderlineOffset: float<pt> option
    /// Underline thickness. None uses renderer defaults.
    UnderlineThickness: float<pt> option
    /// Offset from baseline for strikethrough. None uses renderer defaults.
    StrikethroughOffset: float<pt> option
    /// Strikethrough thickness. None uses renderer defaults.
    StrikethroughThickness: float<pt> option
    /// Baseline shift
    Baseline: BaselineShift
}

/// A span of styled text within a paragraph
and TextSpan =
    /// Plain unstyled text
    | Plain of string
    /// Bold text
    | Bold of string
    /// Italic text
    | Italic of string
    /// Bold italic text
    | BoldItalic of string
    /// Text with explicit style override (font, size, etc.)
    | Styled of TextStyle * string
    /// Text with span style (color, decoration, etc.)
    | Span of SpanStyle * string
    /// Inline image embedded in paragraph flow
    | InlineImage of name: string * width: float<pt> * height: float<pt>
    /// Inline cropped image embedded in paragraph flow
    | InlineCroppedImage of name: string * crop: ImageCrop * width: float<pt> * height: float<pt>
    /// Current page number text, with fallback used before page context is available.
    | PageNumber of fallback: string * style: SpanStyle
    /// Total page count text, with fallback used before page context is available.
    | PageCount of fallback: string * style: SpanStyle

/// Rich text is a sequence of styled spans
and RichText = TextSpan list

/// Document elements
and Element =
    /// A paragraph of text
    | Paragraph of text: string * style: ParagraphStyle option
    /// A paragraph with rich text (bold, italic, etc.)
    | RichParagraph of text: RichText * style: ParagraphStyle option
    /// A heading (level 1-6)
    | Heading of level: int * text: string
    /// A bullet list
    | BulletList of items: ListItem list * style: ListStyle option
    /// A numbered list
    | NumberedList of items: ListItem list * style: ListStyle option
    /// A block quote
    | BlockQuote of elements: Element list
    /// A code block
    | CodeBlock of code: string
    /// A table
    | Table of table: TableDef
    /// An image
    | Image of name: string * width: Dim * caption: string option
    /// A page break
    | PageBreak
    /// Vertical space
    | VerticalSpace of amount: float<pt>
    /// A horizontal rule
    | HorizontalRule of thickness: float<pt>
    /// Styled container (applies style to children)
    | Styled of style: ParagraphStyle * elements: Element list
    /// Multi-column layout
    | Columns of config: ColumnConfig * elements: Element list
    /// Flexbox-style layout
    | Flex of config: FlexConfig * items: FlexItem list
    /// Raw content (pre-built boxes)
    | Raw of boxes: Boxes.Box list
    /// Paragraph with drop cap (large initial letter)
    | DropCapParagraph of text: string * lines: int * style: ParagraphStyle option
    /// Margin note (content placed in margin)
    | MarginNote of content: Element * side: MarginSide
    /// Floating content (anchors to top/bottom of page)
    | Float of content: Element list * position: FloatPosition
    /// Wrapped content (text flows around a box)
    | Wrap of box: Element * side: WrapSide * content: Element list
    /// Container with border and/or background
    | Container of content: Element list * style: ContainerStyle
    /// Reset page number (takes effect on the next page)
    | ResetPageNumber of newNumber: int
    /// Set page number format (takes effect on the next page)
    | SetPageFormat of format: Boxes.PageNumberFormat
    /// Set running page content from this point in the flow
    | SetRunningContent of target: Boxes.RunningContentTarget * distance: float<pt> * content: Element list
    /// Place nested content with generic page/content-box positioning intent.
    | PositionedBlock of positioned: PositionedContent
    /// Place nested content at an absolute page coordinate without consuming flow height.
    | PlacedBlock of x: float<pt> * y: float<pt> * width: float<pt> * height: float<pt> * content: Element list
    /// Page-bottom note content anchored at the current flow position.
    | PageFootnote of content: Element list
    /// Backend-neutral drawing commands in a fixed-size flow block.
    | DrawingBlock of width: float<pt> * height: float<pt> * commands: Drawing.DrawCommand list

/// Generic page running content active from a document or section boundary.
and RunningContentDefinition = {
    /// Header/footer slot to update; source adapters resolve format-specific flags before choosing this target.
    Target: Boxes.RunningContentTarget
    /// Distance from the corresponding page edge.
    Distance: float<pt>
    /// Generic document elements rendered in the running-content slot.
    Content: Element list
}

/// Generic paged-document section. This is a layout region, not a DOCX section mirror.
and DocumentSection = {
    /// Page geometry and other generic page-template settings for this section.
    PageTemplate: PageTemplate
    /// Running content active at the start of this section.
    /// Source-format inheritance and flags must be resolved before populating this field.
    InitialRunningContent: RunningContentDefinition list
    /// Optional page-number restart active at the start of this section.
    PageNumberStart: int option
    /// Flow content belonging to this section.
    Elements: Element list
}

/// Which margin for margin notes
and MarginSide =
    | LeftMargin
    | RightMargin

/// Float position
and FloatPosition =
    | FloatTop
    | FloatBottom

/// Wrap side (which side the box appears, text flows on the other side)
and WrapSide =
    | WrapLeft   // Box on left, text flows right
    | WrapRight  // Box on right, text flows left

/// Default span style helpers
module SpanStyle =
    let plain : SpanStyle = {
        FontName = None
        FontSize = None
        Bold = false
        Italic = false
        Color = None
        Background = None
        Decoration = NoDecoration
        UnderlineOffset = None
        UnderlineThickness = None
        StrikethroughOffset = None
        StrikethroughThickness = None
        Baseline = Normal
    }
    let bold = { plain with Bold = true }
    let italic = { plain with Italic = true }
    let boldItalic = { plain with Bold = true; Italic = true }
    let colored color = { plain with Color = Some color }
    let highlighted bg = { plain with Background = Some bg }
    let underline = { plain with Decoration = Underline }
    let strikethrough = { plain with Decoration = Strikethrough }
    let superscript = { plain with Baseline = Shift 4.0<pt> }
    let subscript = { plain with Baseline = Shift -2.0<pt> }
    /// Combine multiple styles
    let withColor color (style: SpanStyle) = { style with Color = Some color }
    let withBackground bg (style: SpanStyle) = { style with Background = Some bg }
    let withUnderline (style: SpanStyle) = { style with Decoration = Underline }
    let withStrikethrough (style: SpanStyle) = { style with Decoration = Strikethrough }
    let asSuperscript (style: SpanStyle) = { style with Baseline = Shift 4.0<pt> }
    let asSubscript (style: SpanStyle) = { style with Baseline = Shift -2.0<pt> }

/// A complete document
type Document = {
    /// Document title (for PDF metadata)
    Title: string option
    /// Document author (for PDF metadata)
    Author: string option
    /// Stylesheet to use
    Stylesheet: StyleSheet
    /// Page template
    PageTemplate: PageTemplate
    /// Initial running page content active before body flow starts.
    InitialRunningContent: RunningContentDefinition list
    /// Document content
    Elements: Element list
    /// Explicit generic document sections. When present, section metadata drives page geometry and running content.
    /// Source-format section semantics should be flattened before populating this field.
    Sections: DocumentSection list
}

/// Default document settings
module Document =
    let empty = {
        Title = None
        Author = None
        Stylesheet = DefaultStyles.defaults
        PageTemplate = PageTemplate.defaults
        InitialRunningContent = []
        Elements = []
        Sections = []
    }

    let withTitle title doc = { doc with Title = Some title }
    let withAuthor author doc = { doc with Author = Some author }
    let withStylesheet styles doc = { doc with Stylesheet = styles }
    let withPageTemplate template (doc: Document) = { doc with PageTemplate = template }
    let withInitialRunningContent content (doc: Document) = { doc with InitialRunningContent = content }
    let withElements elements (doc: Document) = { doc with Elements = elements }
    let withSections sections (doc: Document) = { doc with Sections = sections }

    let effectiveSections doc =
        if doc.Sections.IsEmpty then
            [{ PageTemplate = doc.PageTemplate; InitialRunningContent = doc.InitialRunningContent; PageNumberStart = None; Elements = doc.Elements }]
        else doc.Sections

    let firstPageTemplate doc =
        match effectiveSections doc with
        | section :: _ -> section.PageTemplate
        | [] -> doc.PageTemplate

    let firstInitialRunningContent doc =
        match effectiveSections doc with
        | section :: _ -> section.InitialRunningContent
        | [] -> doc.InitialRunningContent

    let effectiveElements doc =
        match effectiveSections doc with
        | [] -> []
        | first :: rest ->
            let mutable previousTemplate = first.PageTemplate
            let mutable elements = first.Elements
            for section in rest do
                let controls = [PageBreak] @ (section.PageNumberStart |> Option.map ResetPageNumber |> Option.toList)
                elements <- elements @ controls @ section.Elements
                previousTemplate <- section.PageTemplate
            elements

/// Computation expression builder for documents
type DocumentBuilder() =
    member _.Yield(_) : Element list = []

    member _.Combine(a: Element list, b: Element list) : Element list = a @ b

    member _.Delay(f: unit -> Element list) : Element list = f()

    member _.For(items: 'a seq, body: 'a -> Element list) : Element list =
        items |> Seq.collect body |> List.ofSeq

    member _.Zero() : Element list = []

    /// Add a paragraph
    [<CustomOperation("paragraph")>]
    member _.Paragraph(elems, text) =
        elems @ [Paragraph(text, None)]

    /// Add a paragraph (short alias)
    [<CustomOperation("para")>]
    member _.Para(elems, text) =
        elems @ [Paragraph(text, None)]

    /// Add a styled paragraph
    [<CustomOperation("styledParagraph")>]
    member _.StyledParagraph(elems, text, style) =
        elems @ [Paragraph(text, Some style)]

    /// Add heading level 1
    [<CustomOperation("h1")>]
    member _.H1(elems, text) =
        elems @ [Heading(1, text)]

    /// Add heading level 2
    [<CustomOperation("h2")>]
    member _.H2(elems, text) =
        elems @ [Heading(2, text)]

    /// Add heading level 3
    [<CustomOperation("h3")>]
    member _.H3(elems, text) =
        elems @ [Heading(3, text)]

    /// Add heading at any level
    [<CustomOperation("heading")>]
    member _.Heading(elems, level, text) =
        elems @ [Heading(level, text)]

    /// Add bullet list from strings
    [<CustomOperation("bullets")>]
    member _.Bullets(elems, items: string list) =
        elems @ [BulletList(items |> List.map SimpleItem, None)]

    /// Add numbered list from strings
    [<CustomOperation("numbered")>]
    member _.Numbered(elems, items: string list) =
        elems @ [NumberedList(items |> List.map SimpleItem, None)]

    /// Add block quote
    [<CustomOperation("quote")>]
    member _.Quote(elems, text) =
        elems @ [BlockQuote([Paragraph(text, None)])]

    /// Add code block
    [<CustomOperation("code")>]
    member _.Code(elems, code) =
        elems @ [CodeBlock(code)]

    /// Add page break
    [<CustomOperation("pageBreak")>]
    member _.PageBreak(elems) =
        elems @ [PageBreak]

    /// Add vertical space
    [<CustomOperation("space")>]
    member _.Space(elems, amount: float) =
        elems @ [VerticalSpace(amount * 1.0<pt>)]

    /// Add horizontal rule
    [<CustomOperation("rule")>]
    member _.Rule(elems, ?thickness: float) =
        let t = defaultArg thickness 0.5
        elems @ [HorizontalRule(t * 1.0<pt>)]

    /// Add image
    [<CustomOperation("image")>]
    member _.Image(elems, name, ?width, ?caption) =
        let w = defaultArg width Content
        elems @ [Image(name, w, caption)]

    /// Add multi-column layout
    [<CustomOperation("columns")>]
    member _.Columns(elems, count, content: Element list) =
        let config = { Count = count; Gap = 18.0<pt>; Rule = None }
        elems @ [Columns(config, content)]

    /// Add multi-column layout with gap
    [<CustomOperation("columnsWithGap")>]
    member _.ColumnsWithGap(elems, count, gap, content: Element list) =
        let config = { Count = count; Gap = gap * 1.0<pt>; Rule = None }
        elems @ [Columns(config, content)]

    /// Add multi-column layout with rule
    [<CustomOperation("columnsWithRule")>]
    member _.ColumnsWithRule(elems, count, content: Element list) =
        let config = { Count = count; Gap = 18.0<pt>; Rule = Some 0.5<pt> }
        elems @ [Columns(config, content)]

/// Module containing the document builder instance
module DocumentBuilder =
    /// The document builder instance
    let document = DocumentBuilder()

/// Helper functions for creating elements
module Elements =
    let paragraph text = Paragraph(text, None)
    let styledParagraph style text = Paragraph(text, Some style)
    let h1 text = Heading(1, text)
    let h2 text = Heading(2, text)
    let h3 text = Heading(3, text)
    let heading level text = Heading(level, text)
    let bullets items = BulletList(items |> List.map SimpleItem, None)
    let numbered items = NumberedList(items |> List.map SimpleItem, None)
    let quote text = BlockQuote([Paragraph(text, None)])
    let code text = CodeBlock(text)
    let pageBreak = PageBreak
    let space pts = VerticalSpace(pts * 1.0<pt>)
    let rule thickness = HorizontalRule(thickness * 1.0<pt>)
    let image name = Image(name, Content, None)
    let imageWithWidth name width = Image(name, Fixed(width * 1.0<pt>), None)
    let columns count elements = Columns({ Count = count; Gap = 18.0<pt>; Rule = None }, elements)
    let columnsWithGap count gap elements = Columns({ Count = count; Gap = gap * 1.0<pt>; Rule = None }, elements)
    let columnsWithRule count elements = Columns({ Count = count; Gap = 18.0<pt>; Rule = Some 0.5<pt> }, elements)

/// Helper for creating tables
module Table =
    let column width align = { Width = width; Alignment = align }
    let cell content = { Content = content; ColSpan = 1; RowSpan = 1; Style = None }
    let textCell text = cell [Paragraph(text, None)]
    let styledCell style content = { Content = content; ColSpan = 1; RowSpan = 1; Style = Some style }
    let spanCell colspan content = { Content = content; ColSpan = colspan; RowSpan = 1; Style = None }
    let row cells = { Cells = cells; MinHeight = None; CanSplit = true }
    let keepTogetherRow cells = { Cells = cells; MinHeight = None; CanSplit = false }

    let create columns headerRows bodyRows =
        Table { Columns = columns
                HeaderRows = headerRows
                BodyRows = bodyRows
                FooterRows = []
                SpaceBefore = 0.0<pt>
                SpaceAfter = 0.0<pt> }

    let simple headers rows =
        let cols = headers |> List.map (fun _ -> column (Fixed 100.0<pt>) Breaking.RaggedRight)
        let headerRow = headers |> List.map textCell |> row
        let bodyRows = rows |> List.map (List.map textCell >> row)
        create cols [headerRow] bodyRows

/// Simple markdown-style parsing for inline text styling
module Markdown =
    open System.Text.RegularExpressions

    /// Parse markdown-style text into RichText
    /// Supports: ***bold italic***, **bold**, *italic*, __bold__, _italic_
    let parse (text: string) : RichText =
        if System.String.IsNullOrEmpty text then []
        else
            // Pattern matches styled segments and captures: marker, content
            // Order matters: check *** before ** before *
            let pattern = @"(\*\*\*|___)(.+?)\1|(\*\*|__)(.+?)\3|(\*|_)(.+?)\5"
            let regex = Regex(pattern, RegexOptions.Singleline)

            let mutable spans = []
            let mutable lastEnd = 0

            for m in regex.Matches(text) do
                // Add plain text before this match
                if m.Index > lastEnd then
                    let plain = text.Substring(lastEnd, m.Index - lastEnd)
                    if plain.Length > 0 then
                        spans <- TextSpan.Plain plain :: spans

                // Determine style based on which group matched
                let span =
                    if m.Groups.[1].Success then
                        // *** or ___ = bold italic
                        TextSpan.BoldItalic m.Groups.[2].Value
                    elif m.Groups.[3].Success then
                        // ** or __ = bold
                        TextSpan.Bold m.Groups.[4].Value
                    else
                        // * or _ = italic
                        TextSpan.Italic m.Groups.[6].Value

                spans <- span :: spans
                lastEnd <- m.Index + m.Length

            // Add remaining plain text
            if lastEnd < text.Length then
                let remaining = text.Substring(lastEnd)
                if remaining.Length > 0 then
                    spans <- TextSpan.Plain remaining :: spans

            List.rev spans

    /// Create a RichParagraph from markdown-style text
    let paragraph text = RichParagraph(parse text, None)

    /// Create a styled RichParagraph from markdown-style text
    let styledParagraph style text = RichParagraph(parse text, Some style)
