module Program

open System
open System.IO
open Typeset
open Typeset.Boxes
open Typeset.Document
open Typeset.Layout
open Typeset.Pages
open Typeset.Shaping
open Typeset.Wire
open Typeset.Wire.Codec

let private assertTrue message condition =
    if not condition then failwith message

let private assertThrows<'exn when 'exn :> exn> message action =
    try
        action ()
        failwith message
    with
    | :? 'exn -> ()

let private pt = Length.ofPoints

let private renderConfig () =
    FontRefs.builtinConfig ()

let private sampleDoc assets =
    let blue = Color.rgb 40 80 160
    let red = Color.rgb 180 32 40
    let stroke = { Defaults.stroke blue (pt 1.25) with Dash = [ pt 2.0; pt 1.0 ]; DashOffset = pt 0.5 }
    let textStyle = { Defaults.textStyle with FontName = "Inter"; FontSize = pt 12.5; Bold = true; Color = blue }
    let paragraph = {
        Style = { textStyle with Bold = false }
        Alignment = Justify
        SpaceBefore = pt 6.0
        SpaceAfter = pt 8.0
        Background = Some (Color.rgb 235 242 248)
        LeftIndent = pt 12.0
        RightIndent = pt 3.0
        FirstLineIndent = pt 18.0
        Inlines = [ Text ("Hello wire", textStyle); InlineImage ("img-a", pt 24.0, pt 16.0) ]
    }
    let cell = {
        Style = { Defaults.cellStyle with Background = Some (Color.rgba 240 240 240 255); BorderBottom = Some stroke; PaddingLeft = pt 5.0 }
        ColSpan = 1
        RowSpan = 2
        Blocks = [ Paragraph paragraph ]
    }
    let table = {
        Columns = [ { Width = pt 120.0; Alignment = Left }; { Width = pt 240.0; Alignment = Right } ]
        SpaceBefore = pt 2.0
        SpaceAfter = pt 3.0
        HeaderRows = [ { Cells = [ cell; cell ]; CanSplit = false } ]
        BodyRows = [ { Cells = [ cell; cell ]; CanSplit = true } ]
        FooterRows = []
    }
    let drawing = {
        Width = pt 300.0
        Height = pt 100.0
        Commands = [
            SaveState
            FillRect (red, { X = pt 0.0; Y = pt 0.0; Width = pt 20.0; Height = pt 10.0 })
            StrokePath (stroke, [ MoveTo { X = pt 0.0; Y = pt 0.0 }; LineTo { X = pt 30.0; Y = pt 20.0 }; ClosePath ])
            Transform (1000000L, 0L, 0L, 1000000L, pt 10.0, pt 12.0)
            DrawImage ("img-a", { X = pt 30.0; Y = pt 5.0; Width = pt 40.0; Height = pt 30.0 })
            RestoreState
        ]
    }
    {
        Version = 16
        Page = { Defaults.page with MarginTop = pt 36.0; HeaderDistance = pt 24.0; FooterDistance = pt 30.0; HeaderBlocks = [Paragraph paragraph]; FooterBlocks = [Paragraph paragraph]; FirstPageHeaderBlocks = [Paragraph paragraph]; FirstPageFooterBlocks = [Paragraph paragraph]; EvenPageHeaderBlocks = [Paragraph paragraph]; EvenPageFooterBlocks = [Paragraph paragraph] }
        Assets = assets
        Blocks = [ Paragraph paragraph; PageBreak; SetRunningContent (Header, pt 18.0, [Paragraph paragraph]); Table table; ImageBlock ("img-a", pt 64.0, pt 32.0); DrawingBlock drawing; PlacedBlock ({ X = pt 40.0; Y = pt 500.0; Width = pt 120.0; Height = pt 48.0 }, [Paragraph paragraph]) ]
    }

let private canonicalAssetOrder () =
    let doc = sampleDoc [
        { Id = "z-font"; Kind = Font; Data = [| 9uy; 9uy |] }
        { Id = "a-font-ref"; Kind = FontRef; Data = FontRefs.referenceBytes "builtin:inter-regular" }
        { Id = "img-a"; Kind = Png; Data = [| 1uy; 2uy; 3uy |] }
    ]
    let bytes = encode doc
    let decoded = decode bytes
    assertTrue "Assets should decode in canonical Id order" (decoded.Assets |> List.map _.Id = [ "a-font-ref"; "img-a"; "z-font" ])
    assertTrue "Canonical asset order should be byte-stable" (bytes = encode decoded)

let private stableRoundtrip () =
    let doc = sampleDoc [ { Id = "img-a"; Kind = Png; Data = [| 1uy; 2uy; 3uy |] } ]
    let first = encode doc
    let decoded = decode first
    let second = encode decoded
    assertTrue "Roundtrip should be byte-identical" (first = second)
    assertTrue "Header distance should roundtrip" (decoded.Page.HeaderDistance = pt 24.0)
    assertTrue "Footer distance should roundtrip" (decoded.Page.FooterDistance = pt 30.0)
    assertTrue "Header blocks should roundtrip" (decoded.Page.HeaderBlocks.Length = 1)
    assertTrue "Footer blocks should roundtrip" (decoded.Page.FooterBlocks.Length = 1)
    assertTrue "First-page header blocks should roundtrip" (decoded.Page.FirstPageHeaderBlocks.Length = 1)
    assertTrue "First-page footer blocks should roundtrip" (decoded.Page.FirstPageFooterBlocks.Length = 1)
    assertTrue "Even-page header blocks should roundtrip" (decoded.Page.EvenPageHeaderBlocks.Length = 1)
    assertTrue "Even-page footer blocks should roundtrip" (decoded.Page.EvenPageFooterBlocks.Length = 1)
    assertTrue "Page break blocks should roundtrip" (decoded.Blocks |> List.exists (function PageBreak -> true | _ -> false))
    assertTrue "Running content control blocks should roundtrip" (decoded.Blocks |> List.exists (function SetRunningContent (Header, distance, blocks) -> distance = pt 18.0 && blocks.Length = 1 | _ -> false))
    assertTrue "Placed blocks should roundtrip" (decoded.Blocks |> List.exists (function PlacedBlock (rect, blocks) -> rect.X = pt 40.0 && rect.Width = pt 120.0 && blocks.Length = 1 | _ -> false))
    match decoded.Blocks with
    | _ :: _ :: _ :: Table table :: _ ->
        assertTrue "Header row split policy should roundtrip" (table.HeaderRows.Head.CanSplit = false)
        assertTrue "Body row split policy should roundtrip" (table.BodyRows.Head.CanSplit = true)
    | _ -> failwith "Expected sample table block"
    assertTrue "roundtripStable should report true" (roundtripStable doc)

let private rejectsUnsupportedEncodeVersion () =
    let doc = sampleDoc []
    assertThrows<ArgumentException> "Unsupported encode version should fail" (fun () -> encode { doc with Version = 17 } |> ignore)

let private rejectsMalformedPayloads () =
    let doc = sampleDoc []
    let bytes = encode doc
    let badMagic = Array.copy bytes
    badMagic.[4] <- byte 'X'
    assertThrows<InvalidDataException> "Bad magic should fail" (fun () -> decode badMagic |> ignore)

    let badVersion = Array.copy bytes
    // Header is a length-prefixed magic byte array: 4-byte length + 8-byte magic + 4-byte version.
    badVersion.[15] <- 17uy
    assertThrows<InvalidDataException> "Unsupported decode version should fail" (fun () -> decode badVersion |> ignore)

    let trailing = Array.append bytes [| 0uy |]
    assertThrows<InvalidDataException> "Trailing bytes should fail" (fun () -> decode trailing |> ignore)

let private rendersPdf () =
    let header = {
        Style = Defaults.textStyle
        Alignment = Center
        SpaceBefore = pt 0.0
        SpaceAfter = pt 0.0
        Background = None
        LeftIndent = pt 0.0
        RightIndent = pt 0.0
        FirstLineIndent = pt 0.0
        Inlines = [ Text ("Running header", Defaults.textStyle) ]
    }
    let doc = {
        Version = 16
        Page = { Defaults.page with HeaderDistance = pt 30.0; HeaderBlocks = [Paragraph header]; FirstPageHeaderBlocks = [Paragraph { header with Inlines = [ Text ("First page header", Defaults.textStyle) ] }]; EvenPageHeaderBlocks = [Paragraph { header with Inlines = [ Text ("Even page header", Defaults.textStyle) ] }] }
        Assets = []
        Blocks = [
            Paragraph {
                Style = Defaults.textStyle
                Alignment = Left
                SpaceBefore = pt 0.0
                SpaceAfter = pt 6.0
                Background = None
                LeftIndent = pt 0.0
                RightIndent = pt 0.0
                FirstLineIndent = pt 0.0
                Inlines = [ Text ("Rendered from the stable wire model.", Defaults.textStyle) ]
            }
        ]
    }
    let pdf = Render.toPdfBytes (renderConfig ()) doc
    assertTrue "Wire renderer should produce a PDF header" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private rendersInlineImageParagraph () =
    let png = Convert.FromBase64String("iVBORw0KGgoAAAANSUhEUgAAAAoAAAAKCAYAAACNMs+9AAAAFUlEQVR42mP8/5+hnoEIwDiqkL4KAejfB/hZGqLkAAAAAElFTkSuQmCC")
    let doc = {
        Version = 16
        Page = Defaults.page
        Assets = [ { Id = "img-a"; Kind = Png; Data = png } ]
        Blocks = [
            Paragraph {
                Style = Defaults.textStyle
                Alignment = Left
                SpaceBefore = pt 0.0
                SpaceAfter = pt 6.0
                Background = None
                LeftIndent = pt 0.0
                RightIndent = pt 0.0
                FirstLineIndent = pt 0.0
                Inlines = [ InlineImage ("img-a", pt 28.0, pt 28.0) ]
            }
        ]
    }
    let pdf = Render.toPdfBytes (renderConfig ()) doc
    assertTrue "Wire renderer should preserve image-only paragraphs" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private rendersServerFontRef () =
    let style = { Defaults.textStyle with FontName = "Calibri-BoldItalic" }
    let doc = {
        Version = 16
        Page = Defaults.page
        Assets = [ FontRefs.assetForFace "Calibri-BoldItalic" |> Option.get ]
        Blocks = [
            Paragraph {
                Style = style
                Alignment = Left
                SpaceBefore = pt 0.0
                SpaceAfter = pt 6.0
                Background = None
                LeftIndent = pt 0.0
                RightIndent = pt 0.0
                FirstLineIndent = pt -18.0
                Inlines = [ Text ("Rendered through a server font reference.", style) ]
            }
        ]
    }
    let config = FontRefs.resolveBuiltinFontRefs Typeset.Typeset.defaultConfig doc
    let pdf = Render.toPdfBytes config doc
    assertTrue "Wire renderer should render server-resolved font refs" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private laysOutColspanFromLogicalColumns () =
    let columns = [
        Table.column (Fixed 50.0<pt>) Breaking.RaggedRight
        Table.column (Fixed 60.0<pt>) Breaking.RaggedRight
        Table.column (Fixed 70.0<pt>) Breaking.RaggedRight
    ]
    let rawCell span =
        { Table.cell [Raw [Box.Kern 1.0<pt>]] with ColSpan = span }
    let doc =
        { Document.empty with
            Elements = [
                Element.Table {
                    Columns = columns
                    HeaderRows = []
                    BodyRows = [Table.row [rawCell 2; rawCell 1]]
                    FooterRows = []
                    SpaceBefore = 0.0<pt>
                    SpaceAfter = 0.0<pt>
                }
            ] }
    let shaper = NativeShaper.fromFonts Map.empty
    let items = Layout.layoutDocument shaper doc
    let row =
        items
        |> List.pick (function
            | VItemTableRow (Box.HBox (cells, _, _, _), _, _) -> Some cells
            | _ -> None)
    let widths = row |> List.map HItem.width
    assertTrue "A cell after a colspan should start at the next logical column" (widths = [110.0<pt>; 70.0<pt>])

let private laysOutRowsWithActiveRowspans () =
    let columns = [
        Table.column (Fixed 50.0<pt>) Breaking.RaggedRight
        Table.column (Fixed 60.0<pt>) Breaking.RaggedRight
    ]
    let rawCell = Table.cell [Raw [Box.Kern 1.0<pt>]]
    let doc =
        { Document.empty with
            Elements = [
                Element.Table {
                    Columns = columns
                    HeaderRows = []
                    BodyRows = [Table.keepTogetherRow [{ rawCell with RowSpan = 2 }; rawCell]; Table.row [rawCell]]
                    FooterRows = []
                    SpaceBefore = 0.0<pt>
                    SpaceAfter = 0.0<pt>
                }
            ] }
    let shaper = NativeShaper.fromFonts Map.empty
    let items = Layout.layoutDocument shaper doc
    let rowBoxes =
        items
        |> List.choose (function
            | VItemTableRow (Box.HBox _ as row, _, _) -> Some row
            | _ -> None)
    let rows = rowBoxes |> List.map (function Box.HBox (cells, _, _, _) -> cells | _ -> [])
    let rowSplitFlags =
        items
        |> List.choose (function
            | VItemTableRow (_, _, canSplit) -> Some canSplit
            | _ -> None)
    assertTrue "Table row split policy should be carried in layout items" (rowSplitFlags = [false; true])
    let secondRowWidths = rows.[1] |> List.map HItem.width
    assertTrue "A row after an active rowspan should skip occupied logical columns" (secondRowWidths = [50.0<pt>; 60.0<pt>])
    let firstRowStartsWithPlaceholder =
        match rows.[0].Head with
        | HItemBox (Box.Kern width) -> width = 50.0<pt>
        | _ -> false
    assertTrue "A spanning cell should be deferred until its final covered row" firstRowStartsWithPlaceholder
    let spanHeight =
        match rows.[1].Head with
        | HItemBox box -> Box.height box
        | _ -> 0.0<pt>
    let combinedRowHeight = rowBoxes |> List.sumBy Box.height
    assertTrue "A rendered spanning cell should cover all spanned row heights" (spanHeight = combinedRowHeight)

let private supportsTableLayoutPolicyCallbacks () =
    let columns = [
        Table.column Content Breaking.RaggedRight
        Table.column Content Breaking.RaggedRight
        Table.column Content Breaking.RaggedRight
    ]
    let rawCell = Table.cell [Raw [Box.Kern 1.0<pt>]]
    let doc =
        { Document.empty with
            Elements = [
                Element.Table {
                    Columns = columns
                    HeaderRows = []
                    BodyRows = [Table.row [{ rawCell with ColSpan = 2 }; rawCell]]
                    FooterRows = []
                    SpaceBefore = 0.0<pt>
                    SpaceAfter = 0.0<pt>
                }
            ] }
    let policy =
        { LayoutPolicy.defaults with
            Table =
                { LayoutPolicy.defaults.Table with
                    ResolveColumns = fun _ _ -> [25.0<pt>; 35.0<pt>; 45.0<pt>] } }
    let shaper = NativeShaper.fromFonts Map.empty
    let items = Layout.layoutDocumentWithPolicy policy shaper doc
    let row =
        items
        |> List.pick (function
            | VItemTableRow (Box.HBox (cells, _, _, _), _, _) -> Some cells
            | _ -> None)
    let widths = row |> List.map HItem.width
    assertTrue "Custom table policy should resolve generic column widths" (widths = [60.0<pt>; 45.0<pt>])

let private tableHeadersRepeatAtPageBreaks () =
    let box height = Box.VBox ([], 100.0<pt>, height, 0.0<pt>)
    let header = box 20.0<pt>
    let row = box 60.0<pt>
    let template = { PageTemplate.defaults with Geometry = { PageTemplate.defaults.Geometry with Height = 100.0<pt>; MarginTop = 0.0<pt>; MarginBottom = 0.0<pt> } }
    let pages = PageBreaker.breakPages { PageBreakParams.defaults with Template = template } [
        VItemTableRow (row, [header], false)
        VItemTableRow (row, [header], false)
    ]
    assertTrue "Continuation table rows should create a second page" (pages.Length = 2)
    assertTrue "First page should include header and row" (pages.[0].Content.Length = 2)
    assertTrue "Continuation page should repeat header and include row" (pages.[1].Content.Length = 2)

let private oversizedUnsplittableRowsDoNotLoop () =
    let box height = Box.VBox ([], 100.0<pt>, height, 0.0<pt>)
    let header = box 20.0<pt>
    let row = box 120.0<pt>
    let template = { PageTemplate.defaults with Geometry = { PageTemplate.defaults.Geometry with Height = 100.0<pt>; MarginTop = 0.0<pt>; MarginBottom = 0.0<pt> } }
    let pages = PageBreaker.breakPages { PageBreakParams.defaults with Template = template } [VItemTableRow (row, [header], false)]
    assertTrue "Oversized unsplittable rows should still be placed" (pages.Length = 1 && pages.Head.Content.Length = 2)

[<EntryPoint>]
let main _ =
    stableRoundtrip ()
    canonicalAssetOrder ()
    rejectsUnsupportedEncodeVersion ()
    rejectsMalformedPayloads ()
    rendersPdf ()
    rendersInlineImageParagraph ()
    rendersServerFontRef ()
    laysOutColspanFromLogicalColumns ()
    laysOutRowsWithActiveRowspans ()
    supportsTableLayoutPolicyCallbacks ()
    tableHeadersRepeatAtPageBreaks ()
    oversizedUnsplittableRowsDoNotLoop ()
    0
