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
}

type RenderResult = {
    Pdf: byte[]
    PageCount: int
}

module Convert =

    let defaultOptions = { Fonts = Map.empty }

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

    type private Ctx = {
        Faces: Set<string>
        Text: Inherited
        Path: string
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
    let private textKeys = [ "font"; "size"; "color"; "leading"; "align"; "space_after" ]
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
            SpaceAfter = opt "space_after" (lengthOf ctx "space_after") text.SpaceAfter }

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
        | "doc" -> fail ctx "doc can only be the root node"
        | "span" -> fail ctx "span is inline; wrap it in a p"
        | other -> fail ctx $"unknown node type '{other}'"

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
        }
        if root.Kind <> "doc" then fail ctx $"the root node must be doc, got {root.Kind}"
        checkKeys ctx root
        let ctx = { ctx with Text = applyText ctx root ctx.Text }
        let geometry = pageOf (childCtx ctx "page") (Node.attr "page" root)
        let bodyStyle = paragraphStyle ctx.Text (textStyleOf ctx ctx.Text)
        let stylesheet = { DefaultStyles.defaults with Body = bodyStyle }
        let template = { PageTemplate.defaults with Geometry = geometry }
        let str name = match Node.attr name root with Some (Str s) -> Some s | _ -> None
        let document =
            { Document.empty with
                Title = str "title"
                Author = str "author"
                Stylesheet = stylesheet
                PageTemplate = template
                Elements = blocks ctx root.Children }
        let config =
            { Typeset.defaultConfig with
                Fonts = fonts |> Map.map (fun _ bytes -> Typeset.FontBytes bytes)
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
