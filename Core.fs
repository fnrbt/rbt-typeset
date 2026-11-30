/// Mid-level typesetting API for clients that own their document model.
/// Most callers should use Rbt.Typeset.Document and Rbt.Typeset.Typeset.render; this
/// namespace is for integrations, such as Word printing, that need staged
/// access to shaping, line layout, page layout, and backend-neutral rendering.
namespace Rbt.Typeset.Core

open Rbt.Typeset
open Rbt.Typeset.Shaping
open Rbt.Typeset.Boxes
open Rbt.Typeset.Breaking
open Rbt.Typeset.Pages
open Rbt.Typeset.Drawing

/// Context for staged layout operations.
type Context = {
    Shaper: IShaper
    LineBreakParams: LineBreakParams
    Hyphenate: TextToItems.HyphenationFn option
    HangingPunctuation: BuildLines.HangingPunctuationConfig
    Images: Map<string, ImageInfo>
}

module Context =
    let create (shaper: IShaper) (lineWidth: float<pt>) = {
        Shaper = shaper
        LineBreakParams = { LineBreakParams.defaults with LineWidth = lineWidth }
        Hyphenate = None
        HangingPunctuation = BuildLines.HangingPunctuationConfig.disabled
        Images = Map.empty
    }

    let withLineWidth width ctx =
        { ctx with LineBreakParams = { ctx.LineBreakParams with LineWidth = width } }

    let withLineBreakParams lineBreakParams ctx =
        { ctx with LineBreakParams = lineBreakParams }

    let withHyphenation hyphenate ctx =
        { ctx with Hyphenate = Some hyphenate }

    let withoutHyphenation ctx =
        { ctx with Hyphenate = None }

    let withHangingPunctuation config ctx =
        { ctx with HangingPunctuation = config }

    let enableHangingPunctuation ctx =
        { ctx with HangingPunctuation = BuildLines.HangingPunctuationConfig.defaults }

    let withImages images ctx =
        { ctx with Images = images }

/// Inline fragment style. This intentionally mirrors the low-level box style,
/// while keeping font selection with the fragment for callers such as Word.
type InlineStyle = {
    FontName: string
    FontSize: float<pt>
    Color: Color option
    Background: Color option
    Decoration: InlineDecoration
    UnderlineOffset: float<pt> option
    UnderlineThickness: float<pt> option
    StrikethroughOffset: float<pt> option
    StrikethroughThickness: float<pt> option
    Baseline: InlineBaseline
}

module InlineStyle =
    let create fontName fontSize = {
        FontName = fontName
        FontSize = fontSize
        Color = None
        Background = None
        Decoration = NoDecoration
        UnderlineOffset = None
        UnderlineThickness = None
        StrikethroughOffset = None
        StrikethroughThickness = None
        Baseline = NormalBaseline
    }

    let toBoxStyle style = {
        Color = style.Color
        Background = style.Background
        Decoration = style.Decoration
        UnderlineOffset = style.UnderlineOffset
        UnderlineThickness = style.UnderlineThickness
        StrikethroughOffset = style.StrikethroughOffset
        StrikethroughThickness = style.StrikethroughThickness
        Baseline = style.Baseline
    }

/// Inline content that can be shaped and line-broken without using the document DSL.
type Inline =
    | Text of text: string * style: InlineStyle
    | Image of name: string * width: float<pt> * height: float<pt>
    | CroppedImage of name: string * crop: ImageCrop * width: float<pt> * height: float<pt>
    | Rule of width: float<pt> * thickness: float<pt>
    | FixedSpace of width: float<pt>

/// Paragraph-level options for primitive line layout.
type ParagraphOptions = {
    Width: float<pt> option
    Alignment: Alignment
    FirstLineIndent: float<pt>
    LeftIndent: float<pt>
    RightIndent: float<pt>
    SpaceBefore: float<pt>
    SpaceAfter: float<pt>
    KeepWithNext: bool
}

module ParagraphOptions =
    let defaults = {
        Width = None
        Alignment = RaggedRight
        FirstLineIndent = 0.0<pt>
        LeftIndent = 0.0<pt>
        RightIndent = 0.0<pt>
        SpaceBefore = 0.0<pt>
        SpaceAfter = 0.0<pt>
        KeepWithNext = false
    }

/// A laid out line. Box is kept public so advanced clients can retain exact
/// typesetting primitives and feed them into page layout or renderers.
type Line = {
    Box: Box
    Width: float<pt>
    Height: float<pt>
    Depth: float<pt>
    Baseline: float<pt>
    YOffset: float<pt>
}

/// Paragraph layout result in both line form and flow-item form.
type Paragraph = {
    Lines: Line list
    FlowItems: VItem list
    Width: float<pt>
    Height: float<pt>
}

module Layout =
    let private styledTextBox (style: InlineStyle) (run: ShapedRun) =
        Box.styledText (InlineStyle.toBoxStyle style) run

    let private wordToHItems (ctx: Context) (style: InlineStyle) (word: string) =
        match ctx.Hyphenate with
        | None ->
            [HItemBox (styledTextBox style (ctx.Shaper.Shape word style.FontName style.FontSize))]
        | Some hyphenate ->
            let breakPoints = hyphenate word
            if breakPoints.IsEmpty then
                [HItemBox (styledTextBox style (ctx.Shaper.Shape word style.FontName style.FontSize))]
            else
                let mutable items = []
                let mutable lastPos = 0

                for breakPos in breakPoints do
                    let fragment = word.Substring(lastPos, breakPos - lastPos)
                    if fragment.Length > 0 then
                        let run = ctx.Shaper.Shape fragment style.FontName style.FontSize
                        items <- HItemBox (styledTextBox style run) :: items

                    let hyphenRun = ctx.Shaper.Shape "-" style.FontName style.FontSize
                    items <- HItemDiscretionary (Some (styledTextBox style hyphenRun), None, None) :: items
                    lastPos <- breakPos

                let finalFragment = word.Substring(lastPos)
                if finalFragment.Length > 0 then
                    let run = ctx.Shaper.Shape finalFragment style.FontName style.FontSize
                    items <- HItemBox (styledTextBox style run) :: items

                List.rev items

    let private textToHItems (ctx: Context) (style: InlineStyle) (text: string) =
        if System.String.IsNullOrEmpty text then
            []
        else
            let metrics = ctx.Shaper.GetMetrics style.FontName style.FontSize
            let space = Build.spaceGlue metrics
            let words = text.Split([|' '; '\t'|], System.StringSplitOptions.RemoveEmptyEntries)

            if words.Length = 0 then
                [HItemGlue space]
            else
                let startsWithSpace = System.Char.IsWhiteSpace(text.[0])
                let endsWithSpace = System.Char.IsWhiteSpace(text.[text.Length - 1])

                let wordItems =
                    words
                    |> Array.toList
                    |> List.mapi (fun i word ->
                        let shaped = wordToHItems ctx style word
                        if i = 0 then shaped
                        else [HItemGlue space; HItemPenalty Penalty.zero] @ shaped)
                    |> List.concat

                let withLeading = if startsWithSpace then HItemGlue space :: wordItems else wordItems
                if endsWithSpace then withLeading @ [HItemGlue space] else withLeading

    let inlineToHItems ctx fragment =
        match fragment with
        | Text (text, style) -> textToHItems ctx style text
        | Image (name, width, height) -> [HItemBox (Box.image name width height)]
        | CroppedImage (name, crop, width, height) -> [HItemBox (Box.croppedImage name crop width height)]
        | Rule (width, thickness) -> [HItemBox (Box.hrule width thickness)]
        | FixedSpace width -> [HItemGlue (Glue.fixedWidth width)]

    let inlinesToHItems ctx fragments =
        fragments |> List.collect (inlineToHItems ctx)

    let private applyAlignment alignment items =
        match alignment with
        | Justified -> items
        | RaggedRight -> TextToItems.withRaggedRight items
        | RaggedLeft -> TextToItems.withRaggedLeft items
        | Centered -> TextToItems.withCentered items

    let private indentLines leftIndent lineBoxes =
        if leftIndent <= 0.0<pt> then
            lineBoxes
        else
            lineBoxes
            |> List.map (function
                | Box.HBox (items, width, height, depth) ->
                    Box.HBox (HItemBox (Box.Kern leftIndent) :: items, width + leftIndent, height, depth)
                | other -> other)

    let paragraph (ctx: Context) (options: ParagraphOptions) (fragments: Inline list) : Paragraph =
        let width = options.Width |> Option.defaultValue ctx.LineBreakParams.LineWidth
        let effectiveWidth = width - options.LeftIndent - options.RightIndent

        let items =
            fragments
            |> inlinesToHItems ctx
            |> fun items -> if options.FirstLineIndent <> 0.0<pt> then TextToItems.withIndent options.FirstLineIndent items else items
            |> applyAlignment options.Alignment

        let breakParams = { ctx.LineBreakParams with LineWidth = effectiveWidth; Alignment = options.Alignment }
        let breakResult = KnuthPlass.breakParagraph breakParams items
        let lineBoxes =
            BuildLines.buildLinesWithHanging ctx.HangingPunctuation effectiveWidth breakResult
            |> indentLines options.LeftIndent

        let mutable yOffset = options.SpaceBefore
        let lines =
            lineBoxes
            |> List.map (fun box ->
                let line = {
                    Box = box
                    Width = Box.width box
                    Height = Box.height box
                    Depth = Box.depth box
                    Baseline = yOffset + Box.height box
                    YOffset = yOffset
                }
                yOffset <- yOffset + Box.totalHeight box
                line)

        let flowItems = [
            if options.SpaceBefore > 0.0<pt> then
                yield VItemGlue (Glue.fixedWidth options.SpaceBefore)
            for box in lineBoxes do
                yield VItemBox box
            if options.SpaceAfter > 0.0<pt> then
                yield VItemGlue (Glue.fixedWidth options.SpaceAfter)
            if options.KeepWithNext then
                yield VItemPenalty Penalty.infinity
        ]

        {
            Lines = lines
            FlowItems = flowItems
            Width = width
            Height = flowItems |> List.sumBy VItem.height
        }

    let pages (template: PageTemplate) (items: VItem list) : Page list =
        PageBreaker.breakPages { PageBreakParams.defaults with Template = template } items

/// Backend-neutral drawing commands emitted from positioned boxes/pages.
type DrawCommand = Rbt.Typeset.Drawing.DrawCommand

module Render =
    let private rect color x y width height = Draw.fillRect color x y width height

    let private renderTextDecoration (run: ShapedRun) (style: Rbt.Typeset.Boxes.InlineStyle) x y =
        let width = run.TotalAdvance
        let lineColor = style.Color |> Option.defaultValue Colors.black
        let thickness = max 0.5<pt> (run.FontSize * 0.05)

        match style.Decoration with
        | NoDecoration -> []
        | Underline ->
            [rect lineColor x (y - run.Descender - 1.0<pt>) width thickness]
        | Strikethrough ->
            [rect lineColor x (y + run.Ascender * 0.35) width thickness]
        | UnderlineStrikethrough ->
            [
                rect lineColor x (y - run.Descender - 1.0<pt>) width thickness
                rect lineColor x (y + run.Ascender * 0.35) width thickness
            ]

    let private renderStyledText (run: ShapedRun) (style: Rbt.Typeset.Boxes.InlineStyle) x y =
        let background =
            match style.Background with
            | Some color -> [rect color x (y - run.Descender) run.TotalAdvance (run.Ascender + run.Descender)]
            | None -> []

        let adjustedY =
            match style.Baseline with
            | BaselineShift shift -> y + shift
            | NormalBaseline -> y

        background @ [DrawCommand.DrawText (run, style, x, adjustedY)] @ renderTextDecoration run style x y

    let rec renderBox (box: Box) (x: float<pt>) (y: float<pt>) : DrawCommand list =
        match box with
        | Box.Content (content, width, height, _) ->
            match content with
            | Rbt.Typeset.Boxes.Text run -> [DrawCommand.DrawText (run, Rbt.Typeset.Boxes.InlineStyle.none, x, y)]
            | Rbt.Typeset.Boxes.StyledText (run, style) -> renderStyledText run style x y
            | Rbt.Typeset.Boxes.Rule -> [Draw.fillRect Colors.black x y width height]
            | Rbt.Typeset.Boxes.Image name -> [Draw.image name x y width height]
            | Rbt.Typeset.Boxes.CroppedImage (name, crop) -> [Draw.croppedImage name crop x y width height]
            | Rbt.Typeset.Boxes.Drawing commands -> Draw.placed x y commands

        | Box.HBox (items, _, _, _) when items |> List.exists (function HItemBox (Box.Cell _) -> true | _ -> false) ->
            let stroke (border: BorderStyle) : Rbt.Typeset.BorderGrid.Stroke =
                { Color = border.Color
                  Width = border.Width
                  Style = Some "single"
                  Priority = 0 }

            let renderCellContent content background paddingLeft cellX =
                let width = Box.width content
                let height = Box.height content
                let backgroundCommands = background |> Option.map (fun color -> Draw.fillRect color cellX y width height) |> Option.toList
                backgroundCommands @ renderBox content (cellX + paddingLeft) y

            let dashPattern (width: float<pt>) (style: string option) : float<pt> list =
                match Rbt.Typeset.BorderGrid.styleKey style with
                | "dotted" -> [width; width]
                | "dashed"
                | "dashsmallgap" -> [width * 3.0; width * 1.5]
                | "dotdash"
                | "dashdotstroked" -> [width * 3.0; width * 1.5; width; width * 1.5]
                | "dotdotdash" -> [width * 3.0; width * 1.5; width; width * 1.5; width; width * 1.5]
                | _ -> []

            let strokeParts (width: float<pt>) style =
                let width = max 0.25<pt> width
                Rbt.Typeset.BorderGrid.strokePattern style
                |> List.map (fun (offset, partWidth) -> offset * width, max 0.25<pt> (partWidth * width))

            let renderSegment (segment: Rbt.Typeset.BorderGrid.Segment) =
                strokeParts segment.Stroke.Width segment.Stroke.Style
                |> List.map (fun (offset, width) ->
                    let x1, y1, x2, y2 =
                        if segment.Y1 = segment.Y2 then segment.X1, segment.Y1 + offset, segment.X2, segment.Y2 + offset
                        else segment.X1 + offset, segment.Y1, segment.X2 + offset, segment.Y2
                    let style = { Rbt.Typeset.Drawing.StrokeStyle.create segment.Stroke.Color width with Dash = dashPattern width segment.Stroke.Style }
                    DrawCommand.StrokePath (style, [Rbt.Typeset.Drawing.MoveTo { X = x1; Y = y1 }; Rbt.Typeset.Drawing.LineTo { X = x2; Y = y2 }]))

            let mutable currentX = x
            let mutable contentCommands = []
            let mutable cells: Rbt.Typeset.BorderGrid.Cell list = []
            for item in items do
                match item with
                | HItemBox (Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, _, _)) ->
                    let width = Box.width content
                    let height = Box.height content
                    contentCommands <- contentCommands @ renderCellContent content background paddingLeft currentX
                    cells <- cells @ [{ X = currentX
                                        Y = y
                                        Width = width
                                        Height = height
                                        Edges = { Top = borderTop |> Option.map stroke
                                                  Right = borderRight |> Option.map stroke
                                                  Bottom = borderBottom |> Option.map stroke
                                                  Left = borderLeft |> Option.map stroke } }]
                    currentX <- currentX + width
                | HItemBox child ->
                    contentCommands <- contentCommands @ renderBox child currentX y
                    currentX <- currentX + Box.width child
                | HItemGlue glue -> currentX <- currentX + glue.Width
                | HItemPenalty _ -> ()
                | HItemDiscretionary (_, _, Some noBreak) ->
                    contentCommands <- contentCommands @ renderBox noBreak currentX y
                    currentX <- currentX + Box.width noBreak
                | HItemDiscretionary _ -> ()

            let borderCommands = cells |> Rbt.Typeset.BorderGrid.resolve |> List.collect renderSegment
            contentCommands @ borderCommands

        | Box.HBox (items, _, _, _) ->
            let mutable currentX = x
            let mutable commands = []
            for item in items do
                match item with
                | HItemBox child ->
                    commands <- commands @ renderBox child currentX y
                    currentX <- currentX + Box.width child
                | HItemGlue glue -> currentX <- currentX + glue.Width
                | HItemPenalty _ -> ()
                | HItemDiscretionary (_, _, Some noBreak) ->
                    commands <- commands @ renderBox noBreak currentX y
                    currentX <- currentX + Box.width noBreak
                | HItemDiscretionary _ -> ()
            commands

        | Box.VBox (items, _, height, _) ->
            let mutable currentY = y + height
            let mutable commands = []
            for item in items do
                match item with
                | VItemBox child
                | VItemTableRow (child, _, _) ->
                    currentY <- currentY - Box.height child
                    commands <- commands @ renderBox child x currentY
                    currentY <- currentY - Box.depth child
                | VItemGlue glue -> currentY <- currentY - glue.Width
                | VItemPenalty _
                | VItemMarginNote _
                | VItemFloat _
                | VItemResetPageNumber _
                | VItemSetPageFormat _
                | VItemSetPageGeometry _
                | VItemSetRunningContent _
                | VItemSetRunningContentDynamic _
                | VItemPlaced _
                | VItemPageFootnote _ -> ()
            commands

        | Box.Kern _ -> []

        | Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, _, _) ->
            let width = Box.width content
            let height = Box.height content

            let backgroundCommands =
                match background with
                | Some color -> [Draw.fillRect color x y width height]
                | None -> []

            let borderCommands = [
                match borderTop with
                | Some border -> yield Draw.fillRect border.Color x (y + height - border.Width) width border.Width
                | None -> ()
                match borderBottom with
                | Some border -> yield Draw.fillRect border.Color x y width border.Width
                | None -> ()
                match borderLeft with
                | Some border -> yield Draw.fillRect border.Color x y border.Width height
                | None -> ()
                match borderRight with
                | Some border -> yield Draw.fillRect border.Color (x + width - border.Width) y border.Width height
                | None -> ()
            ]

            backgroundCommands @ borderCommands @ renderBox content (x + paddingLeft) y

        | Box.Rotated (content, angleDeg) ->
            let angleRad = angleDeg * System.Math.PI / 180.0
            let cosA = cos angleRad
            let sinA = sin angleRad
            let contentWidth = Box.width content
            let contentHeight = Box.height content + Box.depth content
            let boxWidth = Box.width box
            let boxHeight = Box.height box
            let centerX = x + boxWidth / 2.0
            let centerY = y + boxHeight / 2.0

            [
                DrawCommand.SaveState
                DrawCommand.Transform {
                    A = cosA
                    B = sinA
                    C = -sinA
                    D = cosA
                    E = centerX - cosA * (contentWidth / 2.0) + sinA * (contentHeight / 2.0)
                    F = centerY - sinA * (contentWidth / 2.0) - cosA * (contentHeight / 2.0)
                }
            ] @ renderBox content 0.0<pt> 0.0<pt> @ [DrawCommand.RestoreState]

    let renderPositionedBox (box: PositionedBox) =
        renderBox box.Box box.X box.Y

    let renderPage (page: Page) : DrawCommand list =
        page.Content |> List.collect renderPositionedBox

    let renderPages (pages: Page list) : DrawCommand list list =
        pages |> List.map renderPage
