/// Render Typeset documents to HTML
namespace Rbt.Typeset.Html

open System
open System.Text
open Rbt.Typeset
open Rbt.Typeset.Styles
open Rbt.Typeset.Document
open Rbt.Typeset.Breaking

/// Options for HTML rendering
type HtmlOptions = {
    /// CSS class prefix (e.g., "ts-" for "ts-paragraph")
    ClassPrefix: string
    /// Include inline styles (for exact rendering)
    InlineStyles: bool
    /// Include a <style> block with base CSS
    IncludeStyleBlock: bool
    /// Use Inter font from Google Fonts
    UseWebFonts: bool
    /// Wrap in full HTML document (vs just the content)
    FullDocument: bool
}

module HtmlOptions =
    /// Default options: inline styles, style block, full document
    let defaults = {
        ClassPrefix = "ts-"
        InlineStyles = true
        IncludeStyleBlock = true
        UseWebFonts = true
        FullDocument = true
    }

    /// Minimal output: just content with inline styles
    let minimal = {
        ClassPrefix = ""
        InlineStyles = true
        IncludeStyleBlock = false
        UseWebFonts = false
        FullDocument = false
    }

    /// For embedding: include styles but no document wrapper
    let embeddable = {
        ClassPrefix = "ts-"
        InlineStyles = true
        IncludeStyleBlock = true
        UseWebFonts = true
        FullDocument = false
    }

/// HTML rendering module
module HtmlBuilder =
    /// Escape HTML special characters
    let private escapeHtml (s: string) =
        if isNull s then ""
        else
            s.Replace("&", "&amp;")
             .Replace("<", "&lt;")
             .Replace(">", "&gt;")
             .Replace("\"", "&quot;")

    /// Convert Color to CSS rgb()
    let private colorToCss (c: Color) =
        let r = int (c.R * 255.0)
        let g = int (c.G * 255.0)
        let b = int (c.B * 255.0)
        sprintf "rgb(%d, %d, %d)" r g b

    /// Convert points to CSS (using pt unit for print fidelity)
    let private ptToCss (v: float<pt>) = sprintf "%.2fpt" (float v)

    /// Convert Alignment to CSS text-align
    let private alignmentToCss (a: Alignment) =
        match a with
        | Justified -> "justify"
        | RaggedRight -> "left"
        | RaggedLeft -> "right"
        | Centered -> "center"

    /// Convert VAlign to CSS vertical-align
    let private valignToCss (v: VAlign) =
        match v with
        | Top -> "top"
        | Middle -> "middle"
        | Bottom -> "bottom"
        | Baseline -> "baseline"

    /// Map font names to web-safe equivalents
    let private mapFontName (name: string) =
        if name.StartsWith("Inter") then
            let weight = if name.Contains("Bold") then "700" else "400"
            let style = if name.Contains("Italic") then "italic" else "normal"
            sprintf "'Inter', sans-serif; font-weight: %s; font-style: %s" weight style
        elif name.StartsWith("Courier") then
            "'Courier New', Courier, monospace"
        elif name.StartsWith("Helvetica") then
            if name.Contains("Bold") then
                "Helvetica, Arial, sans-serif; font-weight: bold"
            else
                "Helvetica, Arial, sans-serif"
        else
            sprintf "'%s', sans-serif" name

    /// Build inline style for TextStyle
    let private textStyleToCss (ts: TextStyle) =
        let parts = ResizeArray<string>()
        parts.Add(sprintf "font-family: %s" (mapFontName ts.FontName))
        parts.Add(sprintf "font-size: %s" (ptToCss ts.FontSize))
        parts.Add(sprintf "color: %s" (colorToCss ts.Color))
        if ts.Tracking <> 0.0<pt> then
            parts.Add(sprintf "letter-spacing: %s" (ptToCss ts.Tracking))
        match ts.Leading with
        | Some l -> parts.Add(sprintf "line-height: %s" (ptToCss l))
        | None -> ()
        String.Join("; ", parts)

    /// Build inline style for ParagraphStyle
    let private paragraphStyleToCss (ps: ParagraphStyle) =
        let parts = ResizeArray<string>()
        parts.Add(textStyleToCss ps.Text)
        parts.Add(sprintf "text-align: %s" (alignmentToCss ps.Alignment))
        if ps.FirstLineIndent <> 0.0<pt> then
            parts.Add(sprintf "text-indent: %s" (ptToCss ps.FirstLineIndent))
        if ps.LeftIndent <> 0.0<pt> then
            parts.Add(sprintf "margin-left: %s" (ptToCss ps.LeftIndent))
        if ps.RightIndent <> 0.0<pt> then
            parts.Add(sprintf "margin-right: %s" (ptToCss ps.RightIndent))
        if ps.SpaceBefore <> 0.0<pt> then
            parts.Add(sprintf "margin-top: %s" (ptToCss ps.SpaceBefore))
        if ps.SpaceAfter <> 0.0<pt> then
            parts.Add(sprintf "margin-bottom: %s" (ptToCss ps.SpaceAfter))
        String.Join("; ", parts)

    /// Build inline style for TableCellStyle
    let private cellStyleToCss (cs: TableCellStyle) =
        let parts = ResizeArray<string>()
        parts.Add(textStyleToCss cs.Text)
        parts.Add(sprintf "text-align: %s" (alignmentToCss cs.Alignment))
        parts.Add(sprintf "vertical-align: %s" (valignToCss cs.VerticalAlign))
        parts.Add(sprintf "padding: %s %s %s %s"
            (ptToCss cs.PaddingTop) (ptToCss cs.PaddingRight)
            (ptToCss cs.PaddingBottom) (ptToCss cs.PaddingLeft))
        match cs.BackgroundColor with
        | Some c -> parts.Add(sprintf "background-color: %s" (colorToCss c))
        | None -> ()
        match cs.BorderTop with
        | Some b -> parts.Add(sprintf "border-top: %s solid %s" (ptToCss b.Width) (colorToCss b.Color))
        | None -> ()
        match cs.BorderRight with
        | Some b -> parts.Add(sprintf "border-right: %s solid %s" (ptToCss b.Width) (colorToCss b.Color))
        | None -> ()
        match cs.BorderBottom with
        | Some b -> parts.Add(sprintf "border-bottom: %s solid %s" (ptToCss b.Width) (colorToCss b.Color))
        | None -> ()
        match cs.BorderLeft with
        | Some b -> parts.Add(sprintf "border-left: %s solid %s" (ptToCss b.Width) (colorToCss b.Color))
        | None -> ()
        String.Join("; ", parts)

    /// Convert SpanStyle to inline CSS
    let private spanStyleToCss (ss: SpanStyle) =
        let parts = ResizeArray<string>()
        match ss.FontName with
        | Some fontName -> parts.Add(sprintf "font-family: %s" (mapFontName fontName))
        | None -> ()
        match ss.FontSize with
        | Some fontSize -> parts.Add(sprintf "font-size: %s" (ptToCss fontSize))
        | None -> ()
        if ss.Bold then parts.Add("font-weight: bold")
        if ss.Italic then parts.Add("font-style: italic")
        match ss.Color with
        | Some c -> parts.Add(sprintf "color: %s" (colorToCss c))
        | None -> ()
        match ss.Background with
        | Some c -> parts.Add(sprintf "background-color: %s" (colorToCss c))
        | None -> ()
        match ss.Decoration with
        | Underline -> parts.Add("text-decoration: underline")
        | Strikethrough -> parts.Add("text-decoration: line-through")
        | UnderlineStrikethrough -> parts.Add("text-decoration: underline line-through")
        | NoDecoration -> ()
        match ss.Baseline with
        | Shift shift when shift <> 0.0<pt> -> parts.Add(sprintf "vertical-align: %.3fpt" (float shift))
        | Shift _ -> ()
        | Normal -> ()
        if parts.Count = 0 then None
        else Some (String.Join("; ", parts))

    /// Render a TextSpan to HTML
    let private renderSpan (span: TextSpan) =
        match span with
        | TextSpan.Plain s -> escapeHtml s
        | TextSpan.Bold s -> sprintf "<strong>%s</strong>" (escapeHtml s)
        | TextSpan.Italic s -> sprintf "<em>%s</em>" (escapeHtml s)
        | TextSpan.BoldItalic s -> sprintf "<strong><em>%s</em></strong>" (escapeHtml s)
        | TextSpan.Styled (ts, s) ->
            sprintf "<span style=\"%s\">%s</span>" (textStyleToCss ts) (escapeHtml s)
        | TextSpan.Span (ss, s) ->
            match spanStyleToCss ss with
            | Some css -> sprintf "<span style=\"%s\">%s</span>" css (escapeHtml s)
            | None -> escapeHtml s
        | TextSpan.InlineImage (name, width, height) ->
            sprintf "<img src=\"%s\" style=\"width: %.3fpt; height: %.3fpt\" />" (escapeHtml name) (float width) (float height)
        | TextSpan.InlineCroppedImage (name, _, width, height) ->
            sprintf "<img src=\"%s\" style=\"width: %.3fpt; height: %.3fpt\" />" (escapeHtml name) (float width) (float height)
        | TextSpan.PageNumber (fallback, ss)
        | TextSpan.PageCount (fallback, ss) ->
            match spanStyleToCss ss with
            | Some css -> sprintf "<span style=\"%s\">%s</span>" css (escapeHtml fallback)
            | None -> escapeHtml fallback

    /// Render RichText to HTML
    let private renderRichText (rt: RichText) =
        rt |> List.map renderSpan |> String.concat ""

    /// Render a table cell (forward declaration for mutual recursion)
    let rec private renderCell (opts: HtmlOptions) (isHeader: bool) (cell: TableCell) (sb: StringBuilder) =
        let tag = if isHeader then "th" else "td"
        sb.Append(sprintf "<%s" tag) |> ignore
        if cell.ColSpan > 1 then
            sb.Append(sprintf " colspan=\"%d\"" cell.ColSpan) |> ignore
        if cell.RowSpan > 1 then
            sb.Append(sprintf " rowspan=\"%d\"" cell.RowSpan) |> ignore
        match cell.Style with
        | Some cs when opts.InlineStyles ->
            sb.Append(sprintf " style=\"%s\"" (cellStyleToCss cs)) |> ignore
        | _ -> ()
        sb.Append(">") |> ignore

        // Render cell content
        for elem in cell.Content do
            renderElement opts elem sb

        sb.Append(sprintf "</%s>" tag) |> ignore

    /// Render a table row
    and private renderRow (opts: HtmlOptions) (isHeader: bool) (row: TableRow) (sb: StringBuilder) =
        sb.AppendLine("<tr>") |> ignore
        for cell in row.Cells do
            renderCell opts isHeader cell sb
        sb.AppendLine("</tr>") |> ignore

    /// Render a table
    and private renderTable (opts: HtmlOptions) (table: TableDef) (sb: StringBuilder) =
        sb.AppendLine("<table style=\"border-collapse: collapse; width: 100%;\">") |> ignore

        // Column definitions (for widths)
        if not (List.isEmpty table.Columns) then
            sb.AppendLine("<colgroup>") |> ignore
            for col in table.Columns do
                let widthStyle =
                    match col.Width with
                    | Fixed w -> sprintf "width: %s;" (ptToCss w)
                    | Percent r -> sprintf "width: %.1f%%;" (float r * 100.0)
                    | _ -> ""
                sb.AppendLine(sprintf "<col style=\"%s\">" widthStyle) |> ignore
            sb.AppendLine("</colgroup>") |> ignore

        // Header
        if not (List.isEmpty table.HeaderRows) then
            sb.AppendLine("<thead>") |> ignore
            for row in table.HeaderRows do
                renderRow opts true row sb
            sb.AppendLine("</thead>") |> ignore

        // Body
        if not (List.isEmpty table.BodyRows) then
            sb.AppendLine("<tbody>") |> ignore
            for row in table.BodyRows do
                renderRow opts false row sb
            sb.AppendLine("</tbody>") |> ignore

        // Footer
        if not (List.isEmpty table.FooterRows) then
            sb.AppendLine("<tfoot>") |> ignore
            for row in table.FooterRows do
                renderRow opts false row sb
            sb.AppendLine("</tfoot>") |> ignore

        sb.AppendLine("</table>") |> ignore

    /// Render a list item
    and private renderListItem (opts: HtmlOptions) (item: ListItem) (sb: StringBuilder) =
        sb.Append("<li>") |> ignore
        match item with
        | SimpleItem s -> sb.Append(escapeHtml s) |> ignore
        | NestedItem elements ->
            for elem in elements do
                renderElement opts elem sb
        sb.AppendLine("</li>") |> ignore

    /// Render a single element
    and private renderElement (opts: HtmlOptions) (elem: Element) (sb: StringBuilder) =
        match elem with
        | Paragraph (text, styleOpt) ->
            match styleOpt with
            | Some ps when opts.InlineStyles ->
                sb.AppendLine(sprintf "<p style=\"%s\">%s</p>" (paragraphStyleToCss ps) (escapeHtml text)) |> ignore
            | _ ->
                sb.AppendLine(sprintf "<p>%s</p>" (escapeHtml text)) |> ignore

        | RichParagraph (richText, styleOpt) ->
            match styleOpt with
            | Some ps when opts.InlineStyles ->
                sb.AppendLine(sprintf "<p style=\"%s\">%s</p>" (paragraphStyleToCss ps) (renderRichText richText)) |> ignore
            | _ ->
                sb.AppendLine(sprintf "<p>%s</p>" (renderRichText richText)) |> ignore

        | Heading (level, text) ->
            let tag = sprintf "h%d" (min 6 (max 1 level))
            sb.AppendLine(sprintf "<%s>%s</%s>" tag (escapeHtml text) tag) |> ignore

        | BulletList (items, _) ->
            sb.AppendLine("<ul>") |> ignore
            for item in items do
                renderListItem opts item sb
            sb.AppendLine("</ul>") |> ignore

        | NumberedList (items, _) ->
            sb.AppendLine("<ol>") |> ignore
            for item in items do
                renderListItem opts item sb
            sb.AppendLine("</ol>") |> ignore

        | BlockQuote elements ->
            sb.AppendLine("<blockquote>") |> ignore
            for e in elements do
                renderElement opts e sb
            sb.AppendLine("</blockquote>") |> ignore

        | CodeBlock code ->
            sb.AppendLine(sprintf "<pre><code>%s</code></pre>" (escapeHtml code)) |> ignore

        | Table table ->
            renderTable opts table sb

        | Image (name, width, caption) ->
            let widthAttr =
                match width with
                | Fixed w -> sprintf " style=\"width: %s\"" (ptToCss w)
                | Percent r -> sprintf " style=\"width: %.1f%%\"" (float r * 100.0)
                | _ -> ""
            sb.Append(sprintf "<figure><img src=\"%s\"%s alt=\"\">" (escapeHtml name) widthAttr) |> ignore
            match caption with
            | Some c -> sb.Append(sprintf "<figcaption>%s</figcaption>" (escapeHtml c)) |> ignore
            | None -> ()
            sb.AppendLine("</figure>") |> ignore

        | PageBreak ->
            sb.AppendLine("<div style=\"page-break-after: always;\"></div>") |> ignore

        | VerticalSpace amount ->
            sb.AppendLine(sprintf "<div style=\"height: %s;\"></div>" (ptToCss amount)) |> ignore

        | HorizontalRule thickness ->
            sb.AppendLine(sprintf "<hr style=\"border: none; border-top: %s solid black; margin: 8pt 0;\">" (ptToCss thickness)) |> ignore

        | Styled (style, elements) ->
            sb.Append(sprintf "<div style=\"%s\">" (paragraphStyleToCss style)) |> ignore
            for e in elements do
                renderElement opts e sb
            sb.AppendLine("</div>") |> ignore

        | Columns (config, elements) ->
            let gapPx = ptToCss config.Gap
            sb.AppendLine(sprintf "<div style=\"column-count: %d; column-gap: %s;\">" config.Count gapPx) |> ignore
            for e in elements do
                renderElement opts e sb
            sb.AppendLine("</div>") |> ignore

        | Flex (config, items) ->
            let direction =
                match config.Direction with
                | Row -> "row"
                | Column -> "column"
            let justify =
                match config.Justify with
                | JustifyStart -> "flex-start"
                | JustifyEnd -> "flex-end"
                | JustifyCenter -> "center"
                | SpaceBetween -> "space-between"
                | SpaceAround -> "space-around"
                | SpaceEvenly -> "space-evenly"
            let align =
                match config.Align with
                | AlignStart -> "flex-start"
                | AlignEnd -> "flex-end"
                | AlignCenter -> "center"
                | AlignStretch -> "stretch"
            sb.AppendLine(sprintf "<div style=\"display: flex; flex-direction: %s; justify-content: %s; align-items: %s; gap: %s;\">"
                direction justify align (ptToCss config.Gap)) |> ignore
            for item in items do
                let flexStyle = sprintf "flex-grow: %.1f; flex-shrink: %.1f;" item.Grow item.Shrink
                sb.Append(sprintf "<div style=\"%s\">" flexStyle) |> ignore
                renderElement opts item.Content sb
                sb.AppendLine("</div>") |> ignore
            sb.AppendLine("</div>") |> ignore

        | Raw _ ->
            // Raw boxes can't be converted to HTML - skip
            sb.AppendLine("<!-- raw boxes not supported in HTML -->") |> ignore

        | DropCapParagraph (text, lines, styleOpt) ->
            // Approximate drop cap with CSS
            let firstChar = if text.Length > 0 then text.[0].ToString() else ""
            let rest = if text.Length > 1 then text.Substring(1) else ""
            let baseStyle = match styleOpt with Some ps -> paragraphStyleToCss ps | None -> ""
            sb.AppendLine(sprintf "<p style=\"%s\">" baseStyle) |> ignore
            sb.Append(sprintf "<span style=\"float: left; font-size: %dem; line-height: 1; margin-right: 0.1em;\">%s</span>"
                (lines + 1) (escapeHtml firstChar)) |> ignore
            sb.Append(escapeHtml rest) |> ignore
            sb.AppendLine("</p>") |> ignore

        | MarginNote (content, side) ->
            let sideStyle =
                match side with
                | LeftMargin -> "left: -120pt"
                | RightMargin -> "right: -120pt"
            sb.AppendLine(sprintf "<aside style=\"position: absolute; width: 100pt; %s; font-size: 0.8em;\">" sideStyle) |> ignore
            renderElement opts content sb
            sb.AppendLine("</aside>") |> ignore

        | Float (content, position) ->
            // Approximate float with CSS
            let posStyle =
                match position with
                | FloatTop -> "margin-bottom: 12pt"
                | FloatBottom -> "margin-top: 12pt"
            sb.AppendLine(sprintf "<div style=\"%s\">" posStyle) |> ignore
            for e in content do
                renderElement opts e sb
            sb.AppendLine("</div>") |> ignore

        | Wrap (box, side, content) ->
            let floatSide =
                match side with
                | WrapLeft -> "left"
                | WrapRight -> "right"
            sb.AppendLine("<div style=\"overflow: hidden;\">") |> ignore
            sb.Append(sprintf "<div style=\"float: %s; margin: 0 12pt 12pt 0;\">" floatSide) |> ignore
            renderElement opts box sb
            sb.AppendLine("</div>") |> ignore
            for e in content do
                renderElement opts e sb
            sb.AppendLine("</div>") |> ignore

        | Container (content, style) ->
            let bgStyle =
                match style.Background with
                | Some c -> sprintf "background-color: rgba(%.0f%%,%.0f%%,%.0f%%,%.2f);" (c.R * 100.0) (c.G * 100.0) (c.B * 100.0) c.A
                | None -> ""
            let borderStyle =
                match style.Border with
                | Some b -> sprintf "border: %s solid rgba(%.0f%%,%.0f%%,%.0f%%,%.2f);" (ptToCss b.Width) (b.Color.R * 100.0) (b.Color.G * 100.0) (b.Color.B * 100.0) b.Color.A
                | None -> ""
            let paddingStyle =
                sprintf "padding: %s %s %s %s;" (ptToCss style.Padding.Top) (ptToCss style.Padding.Right) (ptToCss style.Padding.Bottom) (ptToCss style.Padding.Left)
            sb.AppendLine(sprintf "<div style=\"%s%s%s\">" bgStyle borderStyle paddingStyle) |> ignore
            for e in content do
                renderElement opts e sb
            sb.AppendLine("</div>") |> ignore

        | ResetPageNumber _ ->
            // Page number control is PDF-only, not applicable to HTML
            ()

        | SetPageFormat _ ->
            // Page controls are PDF-only, not applicable to HTML
            ()

        | SetRunningContent _ ->
            // Running content control is PDF-only, not applicable to HTML
            ()

        | PositionedBlock positioned ->
            for e in positioned.Content do
                renderElement opts e sb

        | PlacedBlock (_, _, _, _, content) ->
            for e in content do
                renderElement opts e sb

        | PageFootnote content ->
            sb.AppendLine("<aside class=\"page-footnote\">") |> ignore
            for e in content do
                renderElement opts e sb
            sb.AppendLine("</aside>") |> ignore

        | DrawingBlock (width, height, _) ->
            sb.AppendLine(sprintf "<div style=\"width: %.3fpt; height: %.3fpt\"></div>" (float width) (float height)) |> ignore

    /// Generate the base CSS style block
    let private generateStyleBlock (opts: HtmlOptions) =
        let sb = StringBuilder()
        sb.AppendLine("<style>") |> ignore

        // Reset and base styles
        sb.AppendLine("* { box-sizing: border-box; margin: 0; padding: 0; }") |> ignore
        sb.AppendLine("body { font-family: 'Inter', Helvetica, Arial, sans-serif; font-size: 10pt; line-height: 1.4; color: #000; background: #fff; }") |> ignore

        // Container for print-like rendering
        sb.AppendLine(".ts-document { max-width: 8.5in; margin: 0 auto; padding: 1in; background: white; }") |> ignore

        // Table defaults
        sb.AppendLine("table { border-collapse: collapse; }") |> ignore
        sb.AppendLine("th, td { text-align: left; vertical-align: top; }") |> ignore

        // Headings
        sb.AppendLine("h1 { font-size: 18pt; margin: 18pt 0 12pt 0; }") |> ignore
        sb.AppendLine("h2 { font-size: 14pt; margin: 14pt 0 8pt 0; }") |> ignore
        sb.AppendLine("h3 { font-size: 12pt; margin: 12pt 0 6pt 0; }") |> ignore

        // Paragraphs
        sb.AppendLine("p { margin-bottom: 6pt; }") |> ignore

        // Lists
        sb.AppendLine("ul, ol { margin-left: 24pt; margin-bottom: 6pt; }") |> ignore

        // Code
        sb.AppendLine("pre { font-family: 'Courier New', Courier, monospace; font-size: 9pt; background: #f5f5f5; padding: 8pt; margin-bottom: 6pt; overflow-x: auto; }") |> ignore

        // Blockquote
        sb.AppendLine("blockquote { margin: 12pt 36pt; font-style: italic; }") |> ignore

        // Print styles
        sb.AppendLine("@media print {") |> ignore
        sb.AppendLine("  body { background: none; }") |> ignore
        sb.AppendLine("  .ts-document { max-width: none; margin: 0; padding: 0; }") |> ignore
        sb.AppendLine("}") |> ignore

        sb.AppendLine("</style>") |> ignore
        sb.ToString()

    /// Generate Google Fonts link for Inter
    let private generateFontLink () =
        "<link rel=\"preconnect\" href=\"https://fonts.googleapis.com\">\n" +
        "<link rel=\"preconnect\" href=\"https://fonts.gstatic.com\" crossorigin>\n" +
        "<link href=\"https://fonts.googleapis.com/css2?family=Inter:wght@400;700&display=swap\" rel=\"stylesheet\">"

    /// Render a Document to HTML string with options
    let fromDocumentWithOptions (opts: HtmlOptions) (doc: Document.Document) : string =
        let sb = StringBuilder()

        if opts.FullDocument then
            sb.AppendLine("<!DOCTYPE html>") |> ignore
            sb.AppendLine("<html lang=\"en\">") |> ignore
            sb.AppendLine("<head>") |> ignore
            sb.AppendLine("<meta charset=\"UTF-8\">") |> ignore
            sb.AppendLine("<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">") |> ignore
            match doc.Title with
            | Some title -> sb.AppendLine(sprintf "<title>%s</title>" (escapeHtml title)) |> ignore
            | None -> ()
            if opts.UseWebFonts then
                sb.AppendLine(generateFontLink()) |> ignore
            if opts.IncludeStyleBlock then
                sb.Append(generateStyleBlock opts) |> ignore
            sb.AppendLine("</head>") |> ignore
            sb.AppendLine("<body>") |> ignore
            sb.AppendLine("<div class=\"ts-document\">") |> ignore
        else if opts.IncludeStyleBlock then
            sb.Append(generateStyleBlock opts) |> ignore
            sb.AppendLine("<div class=\"ts-document\">") |> ignore

        // Render all elements
        for elem in Document.Document.effectiveElements doc do
            renderElement opts elem sb

        if opts.FullDocument then
            sb.AppendLine("</div>") |> ignore
            sb.AppendLine("</body>") |> ignore
            sb.AppendLine("</html>") |> ignore
        else if opts.IncludeStyleBlock then
            sb.AppendLine("</div>") |> ignore

        sb.ToString()

    /// Render a Document to HTML string
    let fromDocument (doc: Document.Document) : string =
        fromDocumentWithOptions HtmlOptions.defaults doc

    /// Render just the content (no wrapper, no styles)
    let contentOnly (doc: Document.Document) : string =
        fromDocumentWithOptions HtmlOptions.minimal doc
