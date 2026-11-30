/// Lay out a markup tree: convert it to a Typeset `Document` and render it.
namespace Rbt.Typeset.Markup

open System
open System.Globalization
open System.Text.RegularExpressions
open Rbt.Typeset
open Rbt.Typeset.Breaking
open Rbt.Typeset.Document
open Rbt.Typeset.Pages
open Rbt.Typeset.Styles

type RenderOptions = {
    /// Extra font faces by exact face name ("Crimson", "Crimson-Bold", ...). A family is
    /// usable with bold/italic only when "<family>-Bold"/"-Italic"/"-BoldItalic" exist.
    Fonts: Map<string, byte[]>
    /// Image bytes (PNG or JPEG) by the `src` an `image` node names. An image node may
    /// instead carry its bytes as base64 `data`, which keeps a stored tree self-contained.
    Images: Map<string, byte[]>
}

type RenderResult = {
    Pdf: byte[]
    PageCount: int
}

module Convert =

    let defaultOptions = { Fonts = Map.empty; Images = Map.empty }

    let private builtinFonts () =
        Map.ofList [
            "Inter", FontResources.interRegularBytes ()
            "Inter-Bold", FontResources.interBoldBytes ()
            "Inter-Italic", FontResources.interItalicBytes ()
            "Inter-BoldItalic", FontResources.interBoldItalicBytes ()
        ]

    // ── inherited text settings ─────────────────────────────────────────────

    type private Inherited = {
        Family: string
        Size: float<pt>
        Color: Color
        Leading: float<pt> option
        Align: Alignment
        SpaceAfter: float<pt>
        Bold: bool
        Italic: bool
    }

    /// Images met while converting, named by content hash so repeats embed once.
    type private ImageRegistry(sources: Map<string, byte[]>) =
        let infos = Collections.Generic.Dictionary<string, ImageInfo>()
        member _.Sources = sources
        member _.Add(bytes: byte[]) : string * ImageInfo option =
            let name = "img-" + System.Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).Substring(0, 16).ToLowerInvariant()
            match infos.TryGetValue name with
            | true, info -> name, Some info
            | _ ->
                match ImageInfo.fromBytes bytes with
                | Some info -> infos[name] <- info; name, Some info
                | None -> name, None
        member _.All = infos |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq

    type private Ctx = {
        Faces: Set<string>
        Text: Inherited
        Path: string
        Images: ImageRegistry
    }

    let private fail (ctx: Ctx) message : 'a = raise (MarkupError(ctx.Path, message))

    let private describe = function
        | Num _ -> "number"
        | Str _ -> "string"
        | Bool _ -> "boolean"
        | List _ -> "list"
        | Map _ -> "map"

    // ── attribute values ────────────────────────────────────────────────────

    let private unitRegex = Regex(@"^\s*(-?\d+(?:\.\d+)?|-?\.\d+)\s*(pt|in|mm|cm|px)?\s*$", RegexOptions.Compiled)

    let private lengthOf ctx (name: string) (v: Attr) : float<pt> =
        match v with
        | Num n -> n * 1.0<pt>
        | Str s ->
            let m = unitRegex.Match s
            if not m.Success then fail ctx $"{name}: '{s}' is not a length (use a number of points or e.g. \"1in\", \"3mm\")"
            let n = Double.Parse(m.Groups.[1].Value, CultureInfo.InvariantCulture)
            let scale =
                match m.Groups.[2].Value with
                | "in" -> 72.0
                | "mm" -> 72.0 / 25.4
                | "cm" -> 720.0 / 25.4
                | "px" -> 0.75
                | _ -> 1.0
            n * scale * 1.0<pt>
        | other -> fail ctx $"{name} must be a length, got a {describe other}"

    let private namedColors =
        Map.ofList [
            "black", Colors.black
            "white", Colors.white
            "red", Colors.rgb 0.8 0.1 0.1
            "green", Colors.rgb 0.1 0.55 0.2
            "blue", Colors.rgb 0.1 0.3 0.8
            "gray", Colors.gray 0.5
            "grey", Colors.gray 0.5
        ]

    let private colorOf ctx (name: string) (v: Attr) : Color =
        match v with
        | Str raw ->
            let s = raw.Trim()
            match Map.tryFind (s.ToLowerInvariant()) namedColors with
            | Some c -> c
            | None ->
                let hex = s.TrimStart('#')
                let hex = if hex.Length = 3 then String(hex |> Seq.collect (fun c -> [c; c]) |> Seq.toArray) else hex
                match Int32.TryParse(hex, NumberStyles.HexNumber, CultureInfo.InvariantCulture) with
                | true, value when hex.Length = 6 && s.StartsWith "#" -> Colors.hex value
                | _ -> fail ctx $"{name}: '{s}' is not a color (use #rgb, #rrggbb, or black/white/gray/red/green/blue)"
        | other -> fail ctx $"{name} must be a color string like \"#1f2937\", got a {describe other}"

    let private borderOf ctx (v: Attr option) : BorderStyle option =
        match v with
        | None | Some (Bool false) -> None
        | Some (Bool true) -> Some { Color = Colors.black; Width = 0.5<pt> }
        | Some (Num _ as w) -> Some { Color = Colors.black; Width = lengthOf ctx "border" w }
        | Some (Str s) ->
            // "0.5pt #999" — any order, either part optional.
            let mutable width = 0.5<pt>
            let mutable color = Colors.black
            for part in s.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries) do
                if unitRegex.IsMatch part then width <- lengthOf ctx "border" (Str part)
                else color <- colorOf ctx "border" (Str part)
            Some { Color = color; Width = width }
        | Some (Map entries) ->
            let get k = entries |> List.tryFind (fun (key, _) -> key = k) |> Option.map snd
            let width = get "width" |> Option.map (lengthOf ctx "border.width") |> Option.defaultValue 0.5<pt>
            let color = get "color" |> Option.map (colorOf ctx "border.color") |> Option.defaultValue Colors.black
            Some { Color = color; Width = width }
        | Some (List _) -> fail ctx "border must be true, a width, a string like \"0.5pt #999\", or (:width w :color c)"

    /// CSS-style: one value for all sides, (v h), or (top right bottom left).
    let private paddingOf ctx (v: Attr option) : Padding =
        match v with
        | None -> Padding.zero
        | Some (List sides) ->
            let side = lengthOf ctx "pad"
            match sides with
            | [ a ] -> Padding.all (side a)
            | [ v; h ] -> Padding.symmetric (side v) (side h)
            | [ t; r; b; l ] -> Padding.create (side t) (side r) (side b) (side l)
            | _ -> fail ctx "pad list must have 1, 2, or 4 entries"
        | Some other -> Padding.all (lengthOf ctx "pad" other)

    let private alignOf ctx (v: Attr) =
        match v with
        | Str "left" -> RaggedRight
        | Str "right" -> RaggedLeft
        | Str "center" -> Centered
        | Str "justify" -> Justified
        | _ -> fail ctx "align must be left, right, center, or justify"

    let private valignOf ctx (v: Attr option) =
        match v with
        | None | Some (Str "top") -> VAlign.Top
        | Some (Str "middle") -> VAlign.Middle
        | Some (Str "bottom") -> VAlign.Bottom
        | _ -> fail ctx "valign must be top, middle, or bottom"

    let private truthy (v: Attr option) =
        match v with
        | None | Some (Bool false) -> false
        | Some _ -> true

    // Keys each node kind accepts, so a typo fails loudly instead of silently dropping.
    let private textKeys = [ "font"; "size"; "color"; "leading"; "align"; "space_after"; "bold"; "italic" ]
    let private borderKeys = [ "border"; "border_top"; "border_right"; "border_bottom"; "border_left" ]
    let private strokeKeys = [ "stroke"; "stroke_width"; "dash" ]
    let private allowedKeys =
        Map.ofList [
            "doc", set ([ "title"; "author"; "page"; "hyphenate" ] @ textKeys)
            "p", set ([ "space_before"; "indent"; "keep_with_next"; "bg" ] @ textKeys)
            "h1", set ([ "space_before" ] @ textKeys)
            "h2", set ([ "space_before" ] @ textKeys)
            "h3", set ([ "space_before" ] @ textKeys)
            "span", set [ "font"; "size"; "color"; "bold"; "italic"; "underline"; "strike"; "bg" ]
            "box", set ([ "border"; "bg"; "pad" ] @ textKeys)
            "place", set ([ "x"; "y"; "w"; "h"; "border"; "bg"; "pad"; "valign" ] @ textKeys)
            "hr", set [ "thickness" ]
            "space", set [ "amount" ]
            "pagebreak", Set.empty
            "table", set ([ "columns"; "pad"; "valign"; "space_before" ] @ borderKeys @ textKeys)
            "row", set ([ "header"; "bg"; "pad"; "valign"; "keep"; "min_height" ] @ borderKeys @ textKeys)
            "cell", set ([ "span"; "rowspan"; "bg"; "pad"; "valign" ] @ borderKeys @ textKeys)
            "image", set [ "src"; "data"; "w"; "h"; "align"; "space_after" ]
            "drawing", set [ "w"; "h"; "space_after" ]
            "rect", set ([ "x"; "y"; "w"; "h"; "fill" ] @ strokeKeys)
            "line", set ([ "points" ] @ strokeKeys)
            "polygon", set ([ "points"; "fill" ] @ strokeKeys)
            "circle", set ([ "x"; "y"; "r"; "rx"; "ry"; "fill" ] @ strokeKeys)
            "label", set [ "x"; "y"; "anchor"; "font"; "size"; "color"; "bold"; "italic" ]
            "header", set ([ "pages"; "distance" ] @ textKeys)
            "footer", set ([ "pages"; "distance" ] @ textKeys)
            "pagenumber", Set.empty
            "pagecount", Set.empty
            "ul", set ([ "indent"; "gap"; "bullet" ] @ textKeys)
            "ol", set ([ "indent"; "gap"; "start" ] @ textKeys)
            "li", set textKeys
        ]

    let private checkKeys ctx (node: Node) =
        let allowed =
            allowedKeys |> Map.tryFind node.Kind |> Option.defaultWith (fun () -> fail ctx $"unknown node type '{node.Kind}'")
        for k, _ in node.Attrs do
            if not (allowed.Contains k) then
                let accepted = if allowed.IsEmpty then "no attributes" else String.concat ", " allowed
                fail ctx $"'{node.Kind}' does not accept '{k}' (accepts: {accepted})"

    let private applyText ctx (node: Node) (text: Inherited) : Inherited =
        let opt name f current = match Node.attr name node with Some v -> f v | None -> current
        let family =
            opt "font" (fun v ->
                match v with
                | Str family when ctx.Faces.Contains family -> family
                | Str family ->
                    let families = ctx.Faces |> Seq.filter (fun f -> not (f.Contains '-')) |> String.concat ", "
                    fail ctx $"font '{family}' is not available (available: {families})"
                | _ -> fail ctx "font must be a family name") text.Family
        { text with
            Family = family
            Size = opt "size" (lengthOf ctx "size") text.Size
            Color = opt "color" (colorOf ctx "color") text.Color
            Leading = opt "leading" (lengthOf ctx "leading" >> Some) text.Leading
            Align = opt "align" (alignOf ctx) text.Align
            SpaceAfter = opt "space_after" (lengthOf ctx "space_after") text.SpaceAfter
            Bold = opt "bold" (fun v -> truthy (Some v)) text.Bold
            Italic = opt "italic" (fun v -> truthy (Some v)) text.Italic }

    let private faceName ctx family bold italic =
        let face =
            match bold, italic with
            | true, true -> family + "-BoldItalic"
            | true, false -> family + "-Bold"
            | false, true -> family + "-Italic"
            | false, false -> family
        if ctx.Faces.Contains face then face
        else fail ctx $"font family '{family}' has no face '{face}'"

    let private textStyleOf ctx (text: Inherited) : TextStyle = {
        FontName = faceName ctx text.Family text.Bold text.Italic
        FontSize = text.Size
        Color = text.Color
        Tracking = 0.0<pt>
        Leading = text.Leading
        LineHeightMultiplier = None
    }

    let private emptySpan : SpanStyle = {
        FontName = None; FontSize = None; Bold = false; Italic = false; Color = None; Background = None
        Decoration = TextDecoration.NoDecoration
        UnderlineOffset = None; UnderlineThickness = None; StrikethroughOffset = None; StrikethroughThickness = None
        Baseline = BaselineShift.Normal
    }

    let private childCtx ctx segment = { ctx with Path = ctx.Path + "." + segment }
    let private indexCtx ctx i kind = { ctx with Path = $"{ctx.Path}[{i}].{kind}" }

    // ── images ──────────────────────────────────────────────────────────────

    /// Register an image node's bytes and size it: both of w/h given are used as is, one
    /// keeps the aspect ratio, neither uses the pixel size at 96 dpi.
    let private imageOf ctx (node: Node) : string * float<pt> * float<pt> =
        let bytes =
            match Node.attr "data" node, Node.attr "src" node with
            | Some (Str data), _ ->
                try System.Convert.FromBase64String data
                with _ -> fail ctx "image data must be base64 (PNG or JPEG bytes)"
            | Some _, _ -> fail ctx "image data must be a base64 string"
            | None, Some (Str src) ->
                match Map.tryFind src ctx.Images.Sources with
                | Some bytes -> bytes
                | None -> fail ctx $"image src '{src}' was not supplied to the renderer"
            | None, Some _ -> fail ctx "image src must be a string"
            | None, None -> fail ctx "image requires src or data"
        let name, info = ctx.Images.Add bytes
        let info = info |> Option.defaultWith (fun () -> fail ctx "image is not a PNG or JPEG the renderer can read")
        let len key = Node.attr key node |> Option.map (lengthOf ctx key)
        let pw, ph = float info.PixelWidth, float info.PixelHeight
        let w, h =
            match len "w", len "h" with
            | Some w, Some h -> w, h
            | Some w, None -> w, w * ph / pw
            | None, Some h -> h * pw / ph, h
            | None, None -> pw * 0.75<pt>, ph * 0.75<pt>
        name, w, h

    let private fieldStyle ctx : SpanStyle =
        { emptySpan with FontName = Some (faceName ctx ctx.Text.Family ctx.Text.Bold ctx.Text.Italic)
                         FontSize = Some ctx.Text.Size
                         Color = Some ctx.Text.Color }

    /// Node kinds that are inline content.
    let private inlineKinds = set [ "span"; "image"; "pagenumber"; "pagecount" ]
    let private isInline (child: Child) =
        match child with
        | Text _ -> true
        | Nested node -> inlineKinds.Contains node.Kind

    // ── inline content ──────────────────────────────────────────────────────

    let rec private inlines (ctx: Ctx) (children: Child list) : RichText =
        children
        |> List.mapi (fun i c -> i + 1, c)
        |> List.collect (fun (i, child) ->
            match child with
            | Text s ->
                // Always an exact face: Typeset's own bold/italic derivation uses
                // "-Oblique" names that the bundled families don't have.
                [ TextSpan.Span({ emptySpan with FontName = Some (faceName ctx ctx.Text.Family ctx.Text.Bold ctx.Text.Italic)
                                                 FontSize = Some ctx.Text.Size
                                                 Color = Some ctx.Text.Color }, s) ]
            | Nested node when node.Kind = "span" ->
                let ctx = indexCtx ctx i "span"
                checkKeys ctx node
                let flag name = truthy (Node.attr name node)
                let text = applyText ctx node ctx.Text
                let text = { text with Bold = text.Bold || flag "bold"; Italic = text.Italic || flag "italic" }
                let inner = inlines { ctx with Text = text } node.Children
                let decoration =
                    match flag "underline", flag "strike" with
                    | true, true -> TextDecoration.UnderlineStrikethrough
                    | true, false -> TextDecoration.Underline
                    | false, true -> TextDecoration.Strikethrough
                    | false, false -> TextDecoration.NoDecoration
                let background = Node.attr "bg" node |> Option.map (colorOf ctx "bg")
                if decoration = TextDecoration.NoDecoration && background.IsNone then inner
                else
                    inner |> List.map (function
                        | TextSpan.Span (style, s) ->
                            TextSpan.Span({ style with
                                              Decoration = (if decoration = TextDecoration.NoDecoration then style.Decoration else decoration)
                                              Background = background |> Option.orElse style.Background }, s)
                        | other -> other)
            | Nested node when node.Kind = "image" ->
                let ctx = indexCtx ctx i "image"
                checkKeys ctx node
                let name, w, h = imageOf ctx node
                [ TextSpan.InlineImage(name, w, h) ]
            | Nested node when node.Kind = "pagenumber" || node.Kind = "pagecount" ->
                let ctx = indexCtx ctx i node.Kind
                checkKeys ctx node
                if node.Kind = "pagenumber" then [ TextSpan.PageNumber("0", fieldStyle ctx) ]
                else [ TextSpan.PageCount("0", fieldStyle ctx) ]
            | Nested node -> fail (indexCtx ctx i node.Kind) $"'{node.Kind}' is a block and cannot appear inside text")

    let private paragraphStyle (text: Inherited) (textStyle: TextStyle) : ParagraphStyle = {
        Text = textStyle
        Alignment = text.Align
        FirstLineIndent = 0.0<pt>
        LeftIndent = 0.0<pt>
        RightIndent = 0.0<pt>
        SpaceBefore = 0.0<pt>
        SpaceAfter = text.SpaceAfter
        BackgroundColor = None
        KeepWithNext = false
        KeepTogether = false
    }

    // ── blocks ──────────────────────────────────────────────────────────────

    let rec private blocks (ctx: Ctx) (children: Child list) : Element list =
        children
        |> List.mapi (fun i c -> i + 1, c)
        |> List.collect (fun (i, child) ->
            match child with
            | Text _ -> paragraph (indexCtx ctx i "p") (Node.create "p" [] [ child ])
            | Nested node -> block (indexCtx ctx i node.Kind) node)

    and private paragraph ctx (node: Node) : Element list =
        let headingSize = match node.Kind with "h1" -> 20.0<pt> | "h2" -> 15.0<pt> | "h3" -> 12.0<pt> | _ -> 0.0<pt>
        let isHeading = headingSize > 0.0<pt>
        let text =
            if isHeading then { ctx.Text with Size = headingSize; Bold = true; Leading = None; SpaceAfter = headingSize * 0.4 }
            else ctx.Text
        let text = applyText ctx node text
        let ctx = { ctx with Text = text }
        let spans = inlines ctx node.Children
        let style = paragraphStyle text (textStyleOf ctx text)
        let opt name f current = match Node.attr name node with Some v -> f v | None -> current
        let style =
            { style with
                SpaceBefore = opt "space_before" (lengthOf ctx "space_before") (if isHeading then headingSize * 0.6 else 0.0<pt>)
                FirstLineIndent = opt "indent" (lengthOf ctx "indent") 0.0<pt>
                KeepWithNext = isHeading || truthy (Node.attr "keep_with_next" node)
                BackgroundColor = opt "bg" (colorOf ctx "bg" >> Some) None }
        [ Element.RichParagraph(spans, Some style) ]

    and private block ctx (node: Node) : Element list =
        checkKeys ctx node
        match node.Kind with
        | "p" | "h1" | "h2" | "h3" -> paragraph ctx node
        | "space" ->
            match Node.attr "amount" node with
            | Some amount -> [ Element.VerticalSpace(lengthOf ctx "amount" amount) ]
            | None -> fail ctx "space requires amount"
        | "pagebreak" -> [ Element.PageBreak ]
        | "hr" ->
            let thickness = Node.attr "thickness" node |> Option.map (lengthOf ctx "thickness") |> Option.defaultValue 0.5<pt>
            [ Element.HorizontalRule thickness ]
        | "box" ->
            let ctx = { ctx with Text = applyText ctx node ctx.Text }
            let style =
                { ContainerStyle.empty with
                    Border = borderOf ctx (Node.attr "border" node)
                    Padding = paddingOf ctx (Node.attr "pad" node)
                    Background = Node.attr "bg" node |> Option.map (colorOf ctx "bg") }
            [ Element.Container(blocks ctx node.Children, style) ]
        | "place" ->
            let ctx = { ctx with Text = applyText ctx node ctx.Text }
            let req name =
                match Node.attr name node with
                | Some v -> lengthOf ctx name v
                | None -> fail ctx $"place requires {name}"
            let x, y, w, h = req "x", req "y", req "w", req "h"
            let border = borderOf ctx (Node.attr "border" node)
            let pad = paddingOf ctx (Node.attr "pad" node)
            let cellStyle : TableCellStyle = {
                Text = textStyleOf ctx ctx.Text
                Alignment = ctx.Text.Align
                VerticalAlign = valignOf ctx (Node.attr "valign" node)
                PaddingTop = pad.Top; PaddingRight = pad.Right; PaddingBottom = pad.Bottom; PaddingLeft = pad.Left
                BackgroundColor = Node.attr "bg" node |> Option.map (colorOf ctx "bg")
                BorderTop = border; BorderRight = border; BorderBottom = border; BorderLeft = border
            }
            // A single fixed-height table cell gives the region its full height, padding,
            // border, and vertical alignment; PositionedBlock alone bottom-anchors short content.
            let row = { Cells = [ Table.styledCell cellStyle (blocks ctx node.Children) ]; MinHeight = Some h; CanSplit = false }
            [ Element.PositionedBlock {
                Content = [ Table.create [ Table.column (Dim.Fixed w) ctx.Text.Align ] [] [ row ] ]
                Reference = PlacementReference.Page
                OffsetX = x
                OffsetY = y
                Width = w
                Height = h
                Flow = FlowBehavior.Overlay
                ZIndex = None } ]
        | "table" -> [ tableOf ctx node ]
        | "ul" | "ol" -> [ listOf ctx node ]
        | "image" ->
            let name, w, h = imageOf ctx node
            let text = { ctx.Text with Align = Node.attr "align" node |> Option.map (alignOf ctx) |> Option.defaultValue RaggedRight }
            let text = Node.attr "space_after" node |> Option.map (fun v -> { text with SpaceAfter = lengthOf ctx "space_after" v }) |> Option.defaultValue text
            // An image line takes its height from the image, not the text leading.
            let style = { paragraphStyle text (textStyleOf ctx text) with Text = { textStyleOf ctx text with FontSize = 1.0<pt>; Leading = Some h } }
            [ Element.RichParagraph([ TextSpan.InlineImage(name, w, h) ], Some style) ]
        | "drawing" -> drawingOf ctx node
        | "header" | "footer" ->
            let target, distance, content = runningOf ctx node
            [ Element.SetRunningContent(target, distance, content) ]
        | "row" | "cell" -> fail ctx $"'{node.Kind}' belongs inside a table"
        | "li" -> fail ctx "li belongs inside ul or ol"
        | "rect" | "line" | "polygon" | "circle" | "label" -> fail ctx $"'{node.Kind}' belongs inside a drawing"
        | "pagenumber" | "pagecount" -> fail ctx $"'{node.Kind}' is inline; wrap it in a p"
        | "doc" -> fail ctx "doc can only be the root node"
        | "span" -> fail ctx "span is inline; wrap it in a p"
        | other -> fail ctx $"unknown node type '{other}'"

    /// Cell or list-item content: inline children make one paragraph, otherwise blocks.
    and private contentOf ctx (children: Child list) : Element list =
        if not children.IsEmpty && children |> List.forall isInline then paragraph ctx (Node.create "p" [] children)
        else blocks ctx children

    and private tableOf ctx (node: Node) : Element =
        let ctx = { ctx with Text = applyText ctx node ctx.Text }
        let rows =
            node.Children |> List.mapi (fun i child ->
                match child with
                | Nested row when row.Kind = "row" -> indexCtx ctx (i + 1) "row", row
                | Nested other -> fail (indexCtx ctx (i + 1) other.Kind) $"a table holds rows, not '{other.Kind}'"
                | Text _ -> fail (indexCtx ctx (i + 1) "text") "a table holds rows; put text in a row")
        let cellsOf (rowCtx: Ctx, row: Node) =
            row.Children |> List.mapi (fun i child ->
                match child with
                | Nested cell when cell.Kind = "cell" -> indexCtx rowCtx (i + 1) "cell", cell
                | Nested other when inlineKinds.Contains other.Kind -> indexCtx rowCtx (i + 1) other.Kind, Node.create "cell" [] [ child ]
                | Nested other -> fail (indexCtx rowCtx (i + 1) other.Kind) $"a row holds cells, not '{other.Kind}'"
                | Text _ -> indexCtx rowCtx (i + 1) "cell", Node.create "cell" [] [ child ])
        let columnCount =
            rows |> List.map (fun r -> cellsOf r |> List.sumBy (fun (_, cell) ->
                match Node.attr "span" cell with Some (Num n) -> max 1 (int n) | _ -> 1)) |> List.fold max 0
        let columns =
            match Node.attr "columns" node with
            | None -> List.replicate columnCount { Width = Dim.Fill; Alignment = ctx.Text.Align }
            | Some (List specs) ->
                specs |> List.mapi (fun i spec ->
                    let cctx = { ctx with Path = $"{ctx.Path}.columns[{i + 1}]" }
                    let widthOf (v: Attr) =
                        match v with
                        | Str s when s.Trim() = "*" || s.Trim() = "fill" -> Dim.Fill
                        | Str s when s.Trim().EndsWith "%" ->
                            match Double.TryParse(s.Trim().TrimEnd('%'), NumberStyles.Float, CultureInfo.InvariantCulture) with
                            | true, pct -> Dim.Percent (pct / 100.0 * 1.0<ratio>)
                            | _ -> fail cctx $"'{s}' is not a percentage"
                        | other -> Dim.Fixed (lengthOf cctx "width" other)
                    match spec with
                    | Map entries ->
                        let get k = entries |> List.tryFind (fun (key, _) -> key = k) |> Option.map snd
                        for k, _ in entries do
                            if k <> "width" && k <> "align" then fail cctx $"a column accepts width and align, not '{k}'"
                        { Width = get "width" |> Option.map widthOf |> Option.defaultValue Dim.Fill
                          Alignment = get "align" |> Option.map (alignOf cctx) |> Option.defaultValue ctx.Text.Align }
                    | other -> { Width = widthOf other; Alignment = ctx.Text.Align })
            | Some other -> fail ctx $"columns must be a list of widths or (:width w :align a), got a {describe other}"
        if columns.Length < columnCount then
            fail ctx $"table has {columns.Length} columns but a row has {columnCount} cells"
        // Settings resolve cell, then row, then table.
        let pick name (nodes: Node list) = nodes |> List.tryPick (Node.attr name)
        let side (nodes: Node list) (sideName: string) (c: Ctx) =
            nodes |> List.tryPick (fun n ->
                match Node.attr ("border_" + sideName) n with
                | Some v -> Some (borderOf c (Some v))
                | None -> Node.attr "border" n |> Option.map (fun v -> borderOf c (Some v)))
            |> Option.flatten
        let rowOf (rowCtx: Ctx, row: Node) : bool * TableRow =
            checkKeys rowCtx row
            let rowText = applyText rowCtx row rowCtx.Text
            let mutable column = 0
            let cells =
                cellsOf (rowCtx, row) |> List.map (fun (cellCtx, cell) ->
                    checkKeys cellCtx cell
                    let chain = [ cell; row; node ]
                    let colSpan = match Node.attr "span" cell with Some (Num n) -> max 1 (int n) | _ -> 1
                    let rowSpan = match Node.attr "rowspan" cell with Some (Num n) -> max 1 (int n) | _ -> 1
                    let columnAlign = if column < columns.Length then columns.[column].Alignment else ctx.Text.Align
                    column <- column + colSpan
                    // Paragraphs in a cell have no space after unless the cell or row asks.
                    let text = { rowText with Align = columnAlign; SpaceAfter = 0.0<pt> }
                    let text = match Node.attr "align" row with Some v -> { text with Align = alignOf rowCtx v } | None -> text
                    let text = match Node.attr "space_after" row with Some v -> { text with SpaceAfter = lengthOf rowCtx "space_after" v } | None -> text
                    let text = applyText cellCtx cell text
                    let cctx = { cellCtx with Text = text }
                    let pad =
                        match pick "pad" chain with
                        | Some p -> paddingOf cctx (Some p)
                        | None -> Padding.symmetric 3.0<pt> 4.0<pt>
                    let style : TableCellStyle = {
                        Text = textStyleOf cctx text
                        Alignment = text.Align
                        VerticalAlign = valignOf cctx (pick "valign" chain)
                        PaddingTop = pad.Top; PaddingRight = pad.Right; PaddingBottom = pad.Bottom; PaddingLeft = pad.Left
                        BackgroundColor = pick "bg" [ cell; row ] |> Option.map (colorOf cctx "bg")
                        BorderTop = side chain "top" cctx
                        BorderRight = side chain "right" cctx
                        BorderBottom = side chain "bottom" cctx
                        BorderLeft = side chain "left" cctx }
                    { Content = contentOf cctx cell.Children; ColSpan = colSpan; RowSpan = rowSpan; Style = Some style })
            truthy (Node.attr "header" row),
            { Cells = cells
              MinHeight = Node.attr "min_height" row |> Option.map (lengthOf rowCtx "min_height")
              CanSplit = not (truthy (Node.attr "keep" row)) }
        let built = rows |> List.map rowOf
        Element.Table {
            Columns = columns
            HeaderRows = built |> List.filter fst |> List.map snd
            BodyRows = built |> List.filter (fst >> not) |> List.map snd
            FooterRows = []
            SpaceBefore = Node.attr "space_before" node |> Option.map (lengthOf ctx "space_before") |> Option.defaultValue 0.0<pt>
            SpaceAfter = ctx.Text.SpaceAfter }

    /// Lists are a two-column table (marker, content) so items can hold any blocks.
    and private listOf ctx (node: Node) : Element =
        let ctx = { ctx with Text = applyText ctx node ctx.Text }
        let len name fallback = Node.attr name node |> Option.map (lengthOf ctx name) |> Option.defaultValue fallback
        let indent = len "indent" (ctx.Text.Size * 1.4)
        let gap = len "gap" (ctx.Text.Size * 0.3)
        let start = match Node.attr "start" node with Some (Num n) -> int n | _ -> 1
        let bullet = match Node.attr "bullet" node with Some (Str s) -> s | _ -> "\u2022"
        let items =
            node.Children |> List.mapi (fun i child ->
                match child with
                | Nested li when li.Kind = "li" -> indexCtx ctx (i + 1) "li", li
                | Nested other -> fail (indexCtx ctx (i + 1) other.Kind) $"a list holds li items, not '{other.Kind}'"
                | Text _ -> indexCtx ctx (i + 1) "li", Node.create "li" [] [ child ])
        let cellStyle (c: Ctx) text align : TableCellStyle = {
            Text = textStyleOf c text; Alignment = align; VerticalAlign = VAlign.Top
            PaddingTop = 0.0<pt>; PaddingRight = 0.0<pt>; PaddingBottom = gap; PaddingLeft = 0.0<pt>
            BackgroundColor = None; BorderTop = None; BorderRight = None; BorderBottom = None; BorderLeft = None }
        let rows =
            items |> List.mapi (fun i (itemCtx, li) ->
                checkKeys itemCtx li
                let text = { applyText itemCtx li ctx.Text with SpaceAfter = 0.0<pt> }
                let ictx = { itemCtx with Text = text }
                let marker = if node.Kind = "ol" then $"{start + i}." else bullet
                let markerText = { ctx.Text with SpaceAfter = 0.0<pt>; Bold = false; Italic = false }
                let markerCtx = { ictx with Text = markerText }
                { Cells = [
                    Table.styledCell (cellStyle markerCtx markerText RaggedRight) (paragraph markerCtx (Node.create "p" [] [ Text marker ]))
                    Table.styledCell (cellStyle ictx text text.Align) (contentOf ictx li.Children) ]
                  MinHeight = None
                  CanSplit = true })
        Element.Table {
            Columns = [ { Width = Dim.Fixed indent; Alignment = RaggedRight }; { Width = Dim.Fill; Alignment = ctx.Text.Align } ]
            HeaderRows = []
            BodyRows = rows
            FooterRows = []
            SpaceBefore = 0.0<pt>
            SpaceAfter = max 0.0<pt> (ctx.Text.SpaceAfter - gap) }

    /// A drawing: children use y-down coordinates from the top-left; PDF drawing is y-up.
    and private drawingOf ctx (node: Node) : Element list =
        let req (c: Ctx) (n: Node) name =
            match Node.attr name n with
            | Some v -> lengthOf c name v
            | None -> fail c $"{n.Kind} requires {name}"
        let width, height = req ctx node "w", req ctx node "h"
        let flip (y: float<pt>) = height - y
        let point x y : Drawing.Point = { X = x; Y = flip y }
        let strokeOf (c: Ctx) (n: Node) =
            match Node.attr "stroke" n with
            | None -> None
            | Some color ->
                let w = Node.attr "stroke_width" n |> Option.map (lengthOf c "stroke_width") |> Option.defaultValue 0.75<pt>
                let dash =
                    match Node.attr "dash" n with
                    | None -> []
                    | Some (List parts) -> parts |> List.map (lengthOf c "dash")
                    | Some other -> [ lengthOf c "dash" other ]
                Some { Drawing.StrokeStyle.create (colorOf c "stroke" color) w with Dash = dash }
        let fillOf (c: Ctx) (n: Node) = Node.attr "fill" n |> Option.map (colorOf c "fill")
        let pointsOf (c: Ctx) (n: Node) minimum =
            match Node.attr "points" n with
            | Some (List coords) when coords.Length % 2 = 0 && coords.Length / 2 >= minimum ->
                coords |> List.map (lengthOf c "points") |> List.chunkBySize 2 |> List.map (fun xy -> point xy.[0] xy.[1])
            | _ -> fail c $"{n.Kind} points must be a flat list of x y pairs, at least {minimum} points"
        let shape (c: Ctx) (n: Node) : Drawing.DrawCommand list =
            checkKeys c n
            match n.Kind with
            | "rect" ->
                let x, y, w, h = req c n "x", req c n "y", req c n "w", req c n "h"
                let r : Drawing.Rect = { X = x; Y = flip (y + h); Width = w; Height = h }
                [ match fillOf c n with Some color -> yield Drawing.DrawCommand.FillRect(color, r) | None -> ()
                  match strokeOf c n with Some s -> yield Drawing.DrawCommand.StrokeRect(s, r) | None -> () ]
            | "line" ->
                let pts = pointsOf c n 2
                let path = Drawing.PathSegment.MoveTo pts.Head :: (pts.Tail |> List.map Drawing.PathSegment.LineTo)
                let stroke = strokeOf c n |> Option.defaultValue (Drawing.StrokeStyle.create Colors.black 0.75<pt>)
                [ Drawing.DrawCommand.StrokePath(stroke, path) ]
            | "polygon" ->
                let pts = pointsOf c n 3
                let path = Drawing.PathSegment.MoveTo pts.Head :: (pts.Tail |> List.map Drawing.PathSegment.LineTo) @ [ Drawing.PathSegment.ClosePath ]
                [ match fillOf c n with Some color -> yield Drawing.DrawCommand.FillPath(color, Drawing.FillRule.NonZero, path) | None -> ()
                  match strokeOf c n with Some s -> yield Drawing.DrawCommand.StrokePath(s, path) | None -> () ]
            | "circle" ->
                let cx, cy = req c n "x", req c n "y"
                let r = Node.attr "r" n |> Option.map (lengthOf c "r")
                let rx = Node.attr "rx" n |> Option.map (lengthOf c "rx") |> Option.orElse r |> Option.defaultWith (fun () -> fail c "circle requires r (or rx and ry)")
                let ry = Node.attr "ry" n |> Option.map (lengthOf c "ry") |> Option.orElse r |> Option.defaultValue rx
                // Four cubic arcs; k is the standard quarter-circle control distance.
                let k = 0.5522847498
                let p x y = point (cx + x) (cy + y)
                let path = [
                    Drawing.PathSegment.MoveTo (p rx 0.0<pt>)
                    Drawing.PathSegment.CubicTo (p rx (ry * k), p (rx * k) ry, p 0.0<pt> ry)
                    Drawing.PathSegment.CubicTo (p (-rx * k) ry, p -rx (ry * k), p -rx 0.0<pt>)
                    Drawing.PathSegment.CubicTo (p -rx (-ry * k), p (-rx * k) -ry, p 0.0<pt> -ry)
                    Drawing.PathSegment.CubicTo (p (rx * k) -ry, p rx (-ry * k), p rx 0.0<pt>)
                    Drawing.PathSegment.ClosePath ]
                [ match fillOf c n with Some color -> yield Drawing.DrawCommand.FillPath(color, Drawing.FillRule.NonZero, path) | None -> ()
                  match strokeOf c n with Some s -> yield Drawing.DrawCommand.StrokePath(s, path) | None -> () ]
            | "label" ->
                let text = applyText c n ctx.Text
                let s =
                    n.Children |> List.map (function
                        | Text s -> s
                        | Nested other -> fail c $"a label holds text, not '{other.Kind}'") |> String.concat ""
                let anchor =
                    match Node.attr "anchor" n with
                    | None | Some (Str "start") -> Drawing.AnchorStart
                    | Some (Str "middle") -> Drawing.AnchorMiddle
                    | Some (Str "end") -> Drawing.AnchorEnd
                    | _ -> fail c "anchor must be start, middle, or end"
                [ Drawing.DrawCommand.DrawLabel {
                    Text = s; FontName = faceName c text.Family text.Bold text.Italic; FontSize = text.Size
                    Color = text.Color; X = req c n "x"; Baseline = flip (req c n "y"); Anchor = anchor } ]
            | other -> fail c $"a drawing holds rect, line, polygon, circle, and label, not '{other}'"
        let commands =
            node.Children |> List.mapi (fun i child ->
                match child with
                | Nested n -> shape (indexCtx ctx (i + 1) n.Kind) n
                | Text _ -> fail (indexCtx ctx (i + 1) "text") "text in a drawing goes in a label")
            |> List.concat
        let after = Node.attr "space_after" node |> Option.map (lengthOf ctx "space_after") |> Option.defaultValue ctx.Text.SpaceAfter
        [ Element.DrawingBlock(width, height, commands)
          if after > 0.0<pt> then Element.VerticalSpace after ]

    and private runningOf ctx (node: Node) : Boxes.RunningContentTarget * float<pt> * Element list =
        let ctx = { ctx with Text = applyText ctx node ctx.Text }
        let isHeader = node.Kind = "header"
        let target =
            match Node.attr "pages" node with
            | None | Some (Str "all") -> if isHeader then Boxes.RunningHeader else Boxes.RunningFooter
            | Some (Str "first") -> if isHeader then Boxes.RunningFirstPageHeader else Boxes.RunningFirstPageFooter
            | Some (Str "even") -> if isHeader then Boxes.RunningEvenPageHeader else Boxes.RunningEvenPageFooter
            | _ -> fail ctx "pages must be all, first, or even"
        let distance = Node.attr "distance" node |> Option.map (lengthOf ctx "distance") |> Option.defaultValue 36.0<pt>
        target, distance, blocks ctx node.Children

    let rec private pageOf ctx (v: Attr option) : PageGeometry =
        match v with
        | None -> PageSize.letter
        | Some (Str size) ->
            match size.ToLowerInvariant() with
            | "letter" -> PageSize.letter
            | "a4" -> { PageSize.letter with Width = 595.28<pt>; Height = 841.89<pt> }
            | other -> fail ctx $"unknown page size '{other}' (use letter, a4, or (:width w :height h))"
        | Some (Map entries) ->
            let get k = entries |> List.tryFind (fun (key, _) -> key = k) |> Option.map snd
            for k, _ in entries do
                if not (List.contains k [ "size"; "width"; "height"; "margin" ]) then
                    fail ctx $"page does not accept '{k}' (accepts: size, width, height, margin)"
            let baseGeometry = pageOf ctx (get "size")
            let len name current = get name |> Option.map (lengthOf ctx $"page.{name}") |> Option.defaultValue current
            let m =
                match get "margin" with
                | Some margin -> paddingOf ctx (Some margin)
                | None -> Padding.create baseGeometry.MarginTop baseGeometry.MarginRight baseGeometry.MarginBottom baseGeometry.MarginLeft
            { Width = len "width" baseGeometry.Width
              Height = len "height" baseGeometry.Height
              MarginTop = m.Top; MarginRight = m.Right; MarginBottom = m.Bottom; MarginLeft = m.Left }
        | Some other -> fail ctx $"page must be a size name or (:width w :height h ...), got a {describe other}"

    /// Convert a `doc` tree into a Typeset document and render config.
    let toDocument (options: RenderOptions) (root: Node) : Document.Document * Typeset.Config =
        let fonts = Map.fold (fun acc k v -> Map.add k v acc) (builtinFonts ()) options.Fonts
        let ctx = {
            Faces = fonts |> Map.keys |> Set.ofSeq
            Text = {
                Family = "Inter"; Size = 10.0<pt>; Color = Colors.black; Leading = None
                Align = RaggedRight; SpaceAfter = 6.0<pt>; Bold = false; Italic = false }
            Path = "doc"
            Images = ImageRegistry(options.Images)
        }
        if root.Kind <> "doc" then fail ctx $"the root node must be doc, got {root.Kind}"
        checkKeys ctx root
        let ctx = { ctx with Text = applyText ctx root ctx.Text }
        let geometry = pageOf (childCtx ctx "page") (Node.attr "page" root)
        let bodyStyle = paragraphStyle ctx.Text (textStyleOf ctx ctx.Text)
        let stylesheet = { DefaultStyles.defaults with Body = bodyStyle }
        let template = { PageTemplate.defaults with Geometry = geometry }
        let str name = match Node.attr name root with Some (Str s) -> Some s | _ -> None
        // Headers and footers before any flow content apply from the first page.
        let isRunning = function Nested n -> n.Kind = "header" || n.Kind = "footer" | Text _ -> false
        let leading = root.Children |> List.takeWhile isRunning
        let initial =
            leading |> List.mapi (fun i child ->
                match child with
                | Nested n ->
                    let c = indexCtx ctx (i + 1) n.Kind
                    checkKeys c n
                    let target, distance, content = runningOf c n
                    ({ Target = target; Distance = distance; Content = content } : RunningContentDefinition)
                | Text _ -> failwith "unreachable")
        // Each leading header/footer converts to exactly one SetRunningContent; drop those.
        let elements = blocks ctx root.Children |> List.skip leading.Length
        let document =
            { Document.empty with
                Title = str "title"
                Author = str "author"
                Stylesheet = stylesheet
                PageTemplate = template
                InitialRunningContent = initial
                Elements = elements }
        let config =
            { Typeset.defaultConfig with
                Fonts = fonts |> Map.map (fun _ bytes -> Typeset.FontBytes bytes)
                Images = ctx.Images.All
                Stylesheet = stylesheet
                PageTemplate = template
                Hyphenation = truthy (Node.attr "hyphenate" root) }
        document, config

    let private pageCount (pdf: byte[]) =
        let text = Text.Encoding.Latin1.GetString pdf
        Regex.Matches(text, @"/Type\s*/Page(?![s\w])").Count

    /// Render a `doc` tree to PDF.
    let render (options: RenderOptions) (root: Node) : RenderResult =
        let document, config = toDocument options root
        let pdf = Typeset.render config document
        { Pdf = pdf; PageCount = pageCount pdf }
