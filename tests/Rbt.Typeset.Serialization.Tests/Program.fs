module Program

open System
open System.Diagnostics
open System.IO
open Rbt.Typeset
open Rbt.Typeset.Boxes
open Rbt.Typeset.Document
open Rbt.Typeset.Layout
open Rbt.Typeset.Pages
open Rbt.Typeset.Shaping
open Rbt.Typeset.Wire
open Rbt.Typeset.Wire.Codec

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
    Rbt.Typeset.Serialization.Fonts.builtinConfig ()

let private renderSerialized doc =
    doc |> encode |> Rbt.Typeset.Serialization.Binary.renderPdf (renderConfig ())

let private pdfTextPages (pdf: byte[]) =
    let pdfPath = Path.Combine(Path.GetTempPath(), $"typeset-{Guid.NewGuid():N}.pdf")
    try
        File.WriteAllBytes(pdfPath, pdf)
        let startInfo = ProcessStartInfo("pdftotext", $"{pdfPath} -")
        startInfo.RedirectStandardOutput <- true
        startInfo.RedirectStandardError <- true
        startInfo.UseShellExecute <- false
        use proc = Process.Start(startInfo)
        let stdout = proc.StandardOutput.ReadToEnd()
        let stderr = proc.StandardError.ReadToEnd()
        proc.WaitForExit()
        assertTrue (sprintf "pdftotext should extract rendered PDF text: %s" stderr) (proc.ExitCode = 0)
        stdout.Split('\f') |> Array.map (fun text -> text.Replace("\r", " ").Replace("\n", " "))
    finally
        if File.Exists(pdfPath) then File.Delete(pdfPath)

let private sampleDoc assets =
    let blue = Color.rgb 40 80 160
    let red = Color.rgb 180 32 40
    let crop = ImageCrop.ofFractions 0.25 0.10 0.15 0.05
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
        KeepWithNext = true
        KeepTogether = false
        Inlines = [ Text ("Hello document", textStyle); InlineImage ("img-a", pt 24.0, pt 16.0); InlineCroppedImage ("img-a", crop, pt 18.0, pt 12.0) ]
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
        HeaderRows = [ { Cells = [ cell; cell ]; MinHeight = None; CanSplit = false } ]
        BodyRows = [ { Cells = [ cell; cell ]; MinHeight = Some (pt 30.0); CanSplit = true } ]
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
            DrawCroppedImage ("img-a", crop, { X = pt 72.0; Y = pt 5.0; Width = pt 24.0; Height = pt 18.0 })
            RestoreState
        ]
    }
    {
        Version = 26
        Page = { Defaults.page with MarginTop = pt 36.0; HeaderDistance = pt 24.0; FooterDistance = pt 30.0; HeaderBlocks = [Paragraph paragraph]; FooterBlocks = [Paragraph paragraph]; FirstPageHeaderBlocks = [Paragraph paragraph]; FirstPageFooterBlocks = [Paragraph paragraph]; EvenPageHeaderBlocks = [Paragraph paragraph]; EvenPageFooterBlocks = [Paragraph paragraph] }
        Assets = assets
        Blocks = [ Paragraph paragraph; PageBreak; SetRunningContent (Header, pt 18.0, [Paragraph paragraph]); Table table; ImageBlock ("img-a", pt 64.0, pt 32.0); CroppedImageBlock ("img-a", crop, pt 40.0, pt 24.0); DrawingBlock drawing; PlacedBlock ({ X = pt 40.0; Y = pt 500.0; Width = pt 120.0; Height = pt 48.0 }, [Paragraph paragraph]); PageFootnote [Paragraph paragraph] ]
    }

let private canonicalAssetOrder () =
    let doc = sampleDoc [
        { Id = "z-font"; Kind = Font; Data = [| 9uy; 9uy |] }
        { Id = "a-font-ref"; Kind = FontRef; Data = Rbt.Typeset.Serialization.Fonts.referenceBytes "builtin:inter-regular" }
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
    assertTrue "Cropped inline images should roundtrip" (decoded.Page.HeaderBlocks.Head |> function Paragraph para -> para.Inlines |> List.exists (function InlineCroppedImage (_, crop, width, height) -> crop.Left = 250000L && width = pt 18.0 && height = pt 12.0 | _ -> false) | _ -> false)
    assertTrue "Footer blocks should roundtrip" (decoded.Page.FooterBlocks.Length = 1)
    assertTrue "First-page header blocks should roundtrip" (decoded.Page.FirstPageHeaderBlocks.Length = 1)
    assertTrue "First-page footer blocks should roundtrip" (decoded.Page.FirstPageFooterBlocks.Length = 1)
    assertTrue "Even-page header blocks should roundtrip" (decoded.Page.EvenPageHeaderBlocks.Length = 1)
    assertTrue "Even-page footer blocks should roundtrip" (decoded.Page.EvenPageFooterBlocks.Length = 1)
    assertTrue "Page break blocks should roundtrip" (decoded.Blocks |> List.exists (function PageBreak -> true | _ -> false))
    assertTrue "Running content control blocks should roundtrip" (decoded.Blocks |> List.exists (function SetRunningContent (Header, distance, blocks) -> distance = pt 18.0 && blocks.Length = 1 | _ -> false))
    assertTrue "Placed blocks should roundtrip" (decoded.Blocks |> List.exists (function PlacedBlock (rect, blocks) -> rect.X = pt 40.0 && rect.Width = pt 120.0 && blocks.Length = 1 | _ -> false))
    assertTrue "Page footnote blocks should roundtrip" (decoded.Blocks |> List.exists (function PageFootnote blocks -> blocks.Length = 1 | _ -> false))
    assertTrue "Cropped image blocks should roundtrip" (decoded.Blocks |> List.exists (function CroppedImageBlock (_, crop, width, height) -> crop.Left = 250000L && crop.Top = 100000L && width = pt 40.0 && height = pt 24.0 | _ -> false))
    assertTrue "Cropped drawing images should roundtrip" (decoded.Blocks |> List.exists (function DrawingBlock drawing -> drawing.Commands |> List.exists (function DrawCroppedImage (_, crop, rect) -> crop.Left = 250000L && rect.X = pt 72.0 && rect.Width = pt 24.0 | _ -> false) | _ -> false))
    match decoded.Blocks with
    | _ :: _ :: _ :: Table table :: _ ->
        assertTrue "Header row split policy should roundtrip" (table.HeaderRows.Head.CanSplit = false)
        assertTrue "Body row split policy should roundtrip" (table.BodyRows.Head.CanSplit = true)
        assertTrue "Body row min height should roundtrip" (table.BodyRows.Head.MinHeight = Some (pt 30.0))
    | _ -> failwith "Expected sample table block"
    assertTrue "roundtripStable should report true" (roundtripStable doc)

let private rejectsUnsupportedEncodeVersion () =
    let doc = sampleDoc []
    assertThrows<ArgumentException> "Unsupported encode version should fail" (fun () -> encode { doc with Version = 24 } |> ignore)

let private rejectsMalformedPayloads () =
    let doc = sampleDoc []
    let bytes = encode doc
    let badMagic = Array.copy bytes
    badMagic.[4] <- byte 'X'
    assertThrows<InvalidDataException> "Bad magic should fail" (fun () -> decode badMagic |> ignore)

    let badVersion = Array.copy bytes
    // Header is a length-prefixed magic byte array: 4-byte length + 8-byte magic + 4-byte version.
    badVersion.[15] <- 24uy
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
        KeepWithNext = false
        KeepTogether = false
        Inlines = [ Text ("Running header", Defaults.textStyle) ]
    }
    let doc = {
        Version = 26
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
                KeepWithNext = false
                KeepTogether = false
                Inlines = [ Text ("Rendered from the serialized document payload.", Defaults.textStyle) ]
            }
        ]
    }
    let pdf = renderSerialized doc
    assertTrue "Serialized document renderer should produce a PDF header" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private rendersInlineImageParagraph () =
    let png = Convert.FromBase64String("iVBORw0KGgoAAAANSUhEUgAAAAoAAAAKCAYAAACNMs+9AAAAFUlEQVR42mP8/5+hnoEIwDiqkL4KAejfB/hZGqLkAAAAAElFTkSuQmCC")
    let doc = {
        Version = 26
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
                KeepWithNext = false
                KeepTogether = false
                Inlines = [ InlineImage ("img-a", pt 28.0, pt 28.0); InlineCroppedImage ("img-a", ImageCrop.ofFractions 0.5 0.0 0.0 0.0, pt 14.0, pt 28.0) ]
            }
            CroppedImageBlock ("img-a", ImageCrop.ofFractions 0.0 0.5 0.0 0.0, pt 28.0, pt 14.0)
        ]
    }
    let decodedDoc = Rbt.Typeset.Serialization.Binary.deserializeWithConfig (renderConfig ()) (encode doc)
    let hasInlineImages =
        decodedDoc.Elements
        |> List.exists (function
            | Rbt.Typeset.Document.RichParagraph (spans, _) ->
                spans |> List.exists (function Rbt.Typeset.Document.TextSpan.InlineImage _ | Rbt.Typeset.Document.TextSpan.InlineCroppedImage _ -> true | _ -> false)
            | _ -> false)
    assertTrue "Serialized inline image paragraph should decode as rich paragraph inline image spans" hasInlineImages
    let pdf = renderSerialized doc
    assertTrue "Serialized document renderer should preserve image-only paragraphs" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private lowersCroppedImagesToClippedPdfOps () =
    let point value = value * 1.0<Rbt.Typeset.pt>
    let crop = Rbt.Typeset.ImageCrop.create 0.25 0.10 0.25 0.20
    let rect = Rbt.Typeset.Drawing.Draw.rect (point 10.0) (point 20.0) (point 40.0) (point 30.0)
    let ctx: Rbt.Typeset.Drawing.Pdf.Context = { Fonts = Map.empty; Images = Map.ofList [ "img-a", "Im1" ] }
    let ops = Rbt.Typeset.Drawing.Pdf.toDrawOps ctx (Rbt.Typeset.Drawing.DrawCommand.DrawCroppedImage ("img-a", crop, rect))
    assertTrue "Cropped image should clip to destination rectangle" (ops |> List.exists (function Rbt.Pdf.Draw.DrawOp.ClipPath -> true | _ -> false))
    assertTrue "Cropped image should draw the image object" (ops |> List.exists (function Rbt.Pdf.Draw.DrawOp.DrawXObject "Im1" -> true | _ -> false))
    assertTrue "Cropped image should expand and offset the source image" (
        ops |> List.exists (function
            | Rbt.Pdf.Draw.DrawOp.Transform (80.0, 0.0, 0.0, height, -10.0, y) -> abs (height - 42.857142857142854) < 0.0001 && abs (y - 11.428571428571429) < 0.0001
            | _ -> false))

let private rendersServerFontRef () =
    let style = { Defaults.textStyle with FontName = "Calibri-BoldItalic" }
    let doc = {
        Version = 26
        Page = Defaults.page
        Assets = [ Rbt.Typeset.Serialization.Fonts.assetForFace "Calibri-BoldItalic" |> Option.get ]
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
                KeepWithNext = false
                KeepTogether = false
                Inlines = [ Text ("Rendered through a server font reference.", style) ]
            }
        ]
    }
    let pdf = renderSerialized doc
    assertTrue "Serialized document renderer should render server-resolved font refs" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private serializesDocumentModel () =
    let noteStyle = { Rbt.Typeset.Styles.DefaultStyles.body with SpaceBefore = 0.0<pt>; SpaceAfter = 0.0<pt> }
    let doc = {
        Rbt.Typeset.Document.Document.empty with
            PageTemplate = { Rbt.Typeset.Pages.PageTemplate.defaults with Geometry = { Rbt.Typeset.Pages.PageSize.letter with MarginTop = 36.0<pt>; MarginBottom = 36.0<pt> } }
            InitialRunningContent = [
                { Target = Rbt.Typeset.Boxes.RunningHeader; Distance = 18.0<pt>; Content = [Rbt.Typeset.Document.RichParagraph ([Rbt.Typeset.Document.TextSpan.Span ({ Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 10.0<pt> }, "Header page "); Rbt.Typeset.Document.TextSpan.PageNumber ("1", { Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 10.0<pt> })], None)] }
            ]
            Elements = [
                Rbt.Typeset.Document.RichParagraph ([
                    Rbt.Typeset.Document.TextSpan.Span ({ Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 12.0<pt> }, "Serialized from the document model ")
                    Rbt.Typeset.Document.TextSpan.InlineImage ("img-a", 10.0<pt>, 10.0<pt>)
                    Rbt.Typeset.Document.TextSpan.InlineCroppedImage ("img-a", Rbt.Typeset.ImageCrop.create 0.5 0.0 0.0 0.0, 5.0<pt>, 10.0<pt>)
                    Rbt.Typeset.Document.TextSpan.PageNumber ("1", { Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 12.0<pt> })
                    Rbt.Typeset.Document.TextSpan.PageCount ("1", { Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 12.0<pt> })
                ], None)
                Rbt.Typeset.Document.Table {
                    Columns = [{ Width = Fixed 120.0<pt>; Alignment = Breaking.RaggedRight }]
                    HeaderRows = [{ Cells = [{ Content = [Rbt.Typeset.Document.Paragraph ("Header", None)]; ColSpan = 1; RowSpan = 1; Style = None }]; MinHeight = None; CanSplit = true }]
                    BodyRows = [{ Cells = [{ Content = [Rbt.Typeset.Document.Paragraph ("Cell", None)]; ColSpan = 1; RowSpan = 1; Style = None }]; MinHeight = None; CanSplit = true }]
                    FooterRows = []
                    SpaceBefore = 4.0<pt>
                    SpaceAfter = 4.0<pt>
                }
                Rbt.Typeset.Document.PageFootnote [Rbt.Typeset.Document.Paragraph ("Document-model page-bottom note", Some noteStyle)]
                Rbt.Typeset.Document.PositionedBlock {
                    Content = [Rbt.Typeset.Document.Paragraph ("Neutral positioned block", None)]
                    Reference = Rbt.Typeset.Document.ContentBox
                    OffsetX = 24.0<pt>
                    OffsetY = 36.0<pt>
                    Width = 120.0<pt>
                    Height = 48.0<pt>
                    Flow = Rbt.Typeset.Document.Overlay
                    ZIndex = Some 2
                }
            ]
    }
    let png = Convert.FromBase64String("iVBORw0KGgoAAAANSUhEUgAAAAoAAAAKCAYAAACNMs+9AAAAFUlEQVR42mP8/5+hnoEIwDiqkL4KAejfB/hZGqLkAAAAAElFTkSuQmCC")
    let bytes = Rbt.Typeset.Serialization.Binary.serializeWithAssets [{ Id = "img-a"; Kind = Rbt.Typeset.Serialization.Binary.AssetKind.Png; Data = png }] doc
    let decoded = Rbt.Typeset.Serialization.Binary.deserializeWithConfig (renderConfig ()) bytes
    assertTrue "Document serialization should decode to canonical document elements" (decoded.Elements |> List.exists (function Rbt.Typeset.Document.PageFootnote _ -> true | _ -> false))
    assertTrue "Document serialization should preserve initial running content" (decoded.InitialRunningContent |> List.exists (fun content -> content.Target = Rbt.Typeset.Boxes.RunningHeader && content.Content.Length = 1))
    assertTrue "Document serialization should preserve inline image spans" (decoded.Elements |> List.exists (function Rbt.Typeset.Document.RichParagraph (spans, _) -> spans |> List.exists (function Rbt.Typeset.Document.TextSpan.InlineImage _ -> true | _ -> false) | _ -> false))
    assertTrue "Document serialization should preserve page field spans" (decoded.Elements |> List.exists (function Rbt.Typeset.Document.RichParagraph (spans, _) -> spans |> List.exists (function Rbt.Typeset.Document.TextSpan.PageNumber _ | Rbt.Typeset.Document.TextSpan.PageCount _ -> true | _ -> false) | _ -> false))
    assertTrue "Document serialization should preserve positioned blocks" (decoded.Elements |> List.exists (function Rbt.Typeset.Document.PositionedBlock positioned -> positioned.Reference = Rbt.Typeset.Document.PlacementReference.ContentBox && positioned.Width = 120.0<pt> && positioned.ZIndex = Some 2 | _ -> false))
    let pdf = Rbt.Typeset.Serialization.Binary.renderPdf (renderConfig ()) bytes
    assertTrue "Document serialization should render to PDF" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private serializesDocumentDrawingBlocks () =
    let doc = {
        Rbt.Typeset.Document.Document.empty with
            Elements = [
                Rbt.Typeset.Document.DrawingBlock (100.0<pt>, 50.0<pt>, [
                    Rbt.Typeset.Drawing.DrawCommand.FillRect (Rbt.Typeset.Colors.red, Rbt.Typeset.Drawing.Draw.rect 0.0<pt> 0.0<pt> 20.0<pt> 10.0<pt>)
                    Rbt.Typeset.Drawing.DrawCommand.DrawCroppedImage ("img-a", Rbt.Typeset.ImageCrop.create 0.25 0.0 0.0 0.0, Rbt.Typeset.Drawing.Draw.rect 25.0<pt> 0.0<pt> 20.0<pt> 10.0<pt>)
                ])
            ]
    }
    let bytes = Rbt.Typeset.Serialization.Binary.serialize doc
    let decoded = Rbt.Typeset.Serialization.Binary.deserialize bytes
    assertTrue "Document serialization should preserve drawing blocks" (decoded.Elements |> List.exists (function Rbt.Typeset.Document.DrawingBlock (_, _, commands) -> commands.Length = 2 | _ -> false))

let private serializesDocumentSections () =
    let sectionGeometry = { Rbt.Typeset.Pages.PageSize.letterLandscape with MarginTop = 30.0<pt>; MarginBottom = 42.0<pt> }
    let spanStyle = { Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 10.0<pt> }
    let doc = {
        Rbt.Typeset.Document.Document.empty with
            Sections = [
                { PageTemplate = Rbt.Typeset.Pages.PageTemplate.defaults; InitialRunningContent = []; PageNumberStart = None; Elements = [Rbt.Typeset.Document.Paragraph ("First section", None)] }
                {
                    PageTemplate = { Rbt.Typeset.Pages.PageTemplate.defaults with Geometry = sectionGeometry }
                    InitialRunningContent = [
                        { Target = Rbt.Typeset.Boxes.RunningHeader; Distance = 18.0<pt>; Content = [Rbt.Typeset.Document.RichParagraph ([Rbt.Typeset.Document.TextSpan.Span (spanStyle, "Section header page "); Rbt.Typeset.Document.TextSpan.PageNumber ("5", spanStyle)], None)] }
                        { Target = Rbt.Typeset.Boxes.RunningEvenPageHeader; Distance = 18.0<pt>; Content = [Rbt.Typeset.Document.Paragraph ("Section even header", None)] }
                    ]
                    PageNumberStart = Some 5
                    Elements = [Rbt.Typeset.Document.Paragraph ("Second section", None)]
                }
            ]
    }
    let decoded = Rbt.Typeset.Serialization.Binary.serialize doc |> Rbt.Typeset.Serialization.Binary.deserialize
    assertTrue "Section serialization should preserve explicit sections" (decoded.Sections.Length = 2)
    assertTrue "Section serialization should preserve following page geometry" (decoded.Sections.[1].PageTemplate.Geometry.Width = sectionGeometry.Width && decoded.Sections.[1].PageTemplate.Geometry.MarginBottom = sectionGeometry.MarginBottom)
    assertTrue "Section serialization should preserve page number restart" (decoded.Sections.[1].PageNumberStart = Some 5)
    assertTrue "Section serialization should preserve section running content" (decoded.Sections.[1].InitialRunningContent |> List.exists (fun content -> content.Target = Rbt.Typeset.Boxes.RunningHeader && content.Distance = 18.0<pt> && content.Content.Length = 1))
    assertTrue "Section serialization should preserve section even running content" (decoded.Sections.[1].InitialRunningContent |> List.exists (fun content -> content.Target = Rbt.Typeset.Boxes.RunningEvenPageHeader && content.Content.Length = 1))
    let pdf = Rbt.Typeset.Serialization.Binary.renderPdf (renderConfig ()) (Rbt.Typeset.Serialization.Binary.serialize doc)
    assertTrue "Section running content should render from structural sections" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private rendersStructuralSectionRunningContentText () =
    let spanStyle = { Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 10.0<pt> }
    let header text = [Rbt.Typeset.Document.RichParagraph ([Rbt.Typeset.Document.TextSpan.Span (spanStyle, text)], None)]
    let doc = {
        Rbt.Typeset.Document.Document.empty with
            PageTemplate = { Rbt.Typeset.Pages.PageTemplate.defaults with Geometry = { Rbt.Typeset.Pages.PageTemplate.defaults.Geometry with MarginTop = 54.0<pt>; MarginBottom = 54.0<pt> } }
            Sections = [
                {
                    PageTemplate = { Rbt.Typeset.Pages.PageTemplate.defaults with Geometry = { Rbt.Typeset.Pages.PageTemplate.defaults.Geometry with MarginTop = 54.0<pt>; MarginBottom = 54.0<pt> } }
                    InitialRunningContent = [{ Target = Rbt.Typeset.Boxes.RunningHeader; Distance = 18.0<pt>; Content = header "S1 STRUCTURAL HEADER" }]
                    PageNumberStart = None
                    Elements = [Rbt.Typeset.Document.Paragraph ("Section one body", None)]
                }
                {
                    PageTemplate = { Rbt.Typeset.Pages.PageTemplate.defaults with Geometry = { Rbt.Typeset.Pages.PageTemplate.defaults.Geometry with MarginTop = 54.0<pt>; MarginBottom = 54.0<pt> } }
                    InitialRunningContent = [{ Target = Rbt.Typeset.Boxes.RunningHeader; Distance = 18.0<pt>; Content = header "S2 STRUCTURAL HEADER" }]
                    PageNumberStart = None
                    Elements = [Rbt.Typeset.Document.Paragraph ("Section two body", None)]
                }
            ]
    }
    let pdf = Rbt.Typeset.Serialization.Binary.renderPdf (renderConfig ()) (Rbt.Typeset.Serialization.Binary.serialize doc)
    let pages = pdfTextPages pdf
    assertTrue "Structural section running content should render page one header text" (pages.Length >= 2 && pages.[0].Contains("S1 STRUCTURAL HEADER"))
    assertTrue "Structural section running content should render section two header text" (pages.Length >= 3 && pages.[1].Contains("S2 STRUCTURAL HEADER"))
    assertTrue "Section two should not keep the section one header" (not (pages.[1].Contains("S1 STRUCTURAL HEADER")))

let private rendersInitialRunningContentFromDocumentModel () =
    let spanStyle = { Rbt.Typeset.Document.SpanStyle.plain with FontName = Some "Inter"; FontSize = Some 10.0<pt> }
    let doc = {
        Rbt.Typeset.Document.Document.empty with
            InitialRunningContent = [
                { Target = Rbt.Typeset.Boxes.RunningFooter; Distance = 18.0<pt>; Content = [Rbt.Typeset.Document.RichParagraph ([Rbt.Typeset.Document.TextSpan.Span (spanStyle, "Page "); Rbt.Typeset.Document.TextSpan.PageNumber ("1", spanStyle); Rbt.Typeset.Document.TextSpan.Span (spanStyle, " of "); Rbt.Typeset.Document.TextSpan.PageCount ("1", spanStyle)], None)] }
            ]
            Elements = [Rbt.Typeset.Document.Paragraph ("Document model running content render", None)]
    }
    let pdf = Rbt.Typeset.Typeset.render (renderConfig ()) doc
    assertTrue "Document-model initial running content should render to PDF" (pdf.Length > 4 && pdf.[0..3] = [| byte '%'; byte 'P'; byte 'D'; byte 'F' |])

let private positionedExcludeFlowReservesSpace () =
    let doc flow =
        { Document.empty with
            Elements = [
                Element.PositionedBlock {
                    Content = [Element.Raw [Box.Kern 1.0<pt>]]
                    Reference = Rbt.Typeset.Document.PlacementReference.ContentBox
                    OffsetX = 0.0<pt>
                    OffsetY = 0.0<pt>
                    Width = 80.0<pt>
                    Height = 30.0<pt>
                    Flow = flow
                    ZIndex = None
                }
            ] }
    let shaper = NativeShaper.fromFonts Map.empty
    let overlayItems = Layout.layoutDocument shaper (doc Rbt.Typeset.Document.FlowBehavior.Overlay)
    let excludeItems = Layout.layoutDocument shaper (doc (Rbt.Typeset.Document.FlowBehavior.ExcludeFlow (Rbt.Typeset.Document.WrapLeft, Rbt.Typeset.Styles.Padding.create 4.0<pt> 0.0<pt> 6.0<pt> 0.0<pt>)))
    assertTrue "Overlay positioned content should not reserve flow height" (overlayItems |> List.sumBy VItem.height = 0.0<pt>)
    assertTrue "ExcludeFlow positioned content should reserve generic exclusion height" (excludeItems |> List.sumBy VItem.height = 40.0<pt>)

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

let private pageFootnotesReserveBottomSpace () =
    let box height = Box.VBox ([], 100.0<pt>, height, 0.0<pt>)
    let bodyA = box 40.0<pt>
    let bodyB = box 30.0<pt>
    let note = box 40.0<pt>
    let template = { PageTemplate.defaults with Geometry = { PageTemplate.defaults.Geometry with Height = 100.0<pt>; MarginTop = 0.0<pt>; MarginBottom = 0.0<pt> } }
    let pages = PageBreaker.breakPages { PageBreakParams.defaults with Template = template } [
        VItemBox bodyA
        VItemPageFootnote note
        VItemBox bodyB
    ]
    assertTrue "Page footnote reserve should push following body item to page two" (pages.Length = 2)
    assertTrue "First page should contain body and bottom note" (pages.[0].Content.Length = 2)
    assertTrue "Footnote should sit at page bottom" (pages.[0].Content |> List.exists (fun positioned -> obj.ReferenceEquals(positioned.Box, note) && positioned.Y = 0.0<pt>))
    assertTrue "Second page should contain following body item" (pages.[1].Content |> List.exists (fun positioned -> obj.ReferenceEquals(positioned.Box, bodyB)))

let private positionedZIndexOrdersPageContent () =
    let low: Rbt.Typeset.Boxes.Box = Rbt.Typeset.Boxes.Box.VBox ([VItemBox (Rbt.Typeset.Boxes.Box.Kern 1.0<pt>)], 10.0<pt>, 10.0<pt>, 0.0<pt>)
    let normal: Rbt.Typeset.Boxes.Box = Rbt.Typeset.Boxes.Box.VBox ([VItemBox (Rbt.Typeset.Boxes.Box.Kern 2.0<pt>)], 10.0<pt>, 10.0<pt>, 0.0<pt>)
    let high: Rbt.Typeset.Boxes.Box = Rbt.Typeset.Boxes.Box.VBox ([VItemBox (Rbt.Typeset.Boxes.Box.Kern 3.0<pt>)], 10.0<pt>, 10.0<pt>, 0.0<pt>)
    let template = { PageTemplate.defaults with Geometry = { PageTemplate.defaults.Geometry with Height = 100.0<pt>; MarginTop = 0.0<pt>; MarginBottom = 0.0<pt> } }
    let pages = PageBreaker.breakPages { PageBreakParams.defaults with Template = template } [
        VItemPlaced (high, 0.0<pt>, 0.0<pt>, Some 10)
        VItemPlaced (normal, 0.0<pt>, 0.0<pt>, None)
        VItemPlaced (low, 0.0<pt>, 0.0<pt>, Some -1)
    ]
    let ordered: Rbt.Typeset.Boxes.Box list = pages.Head.Content |> List.map (fun positioned -> positioned.Box)
    assertTrue "Positioned content should paint from lower z-index to higher z-index" (ordered.Length = 3 && obj.ReferenceEquals(ordered.[0], low) && obj.ReferenceEquals(ordered.[1], normal) && obj.ReferenceEquals(ordered.[2], high))

[<EntryPoint>]
let main _ =
    stableRoundtrip ()
    canonicalAssetOrder ()
    rejectsUnsupportedEncodeVersion ()
    rejectsMalformedPayloads ()
    rendersPdf ()
    rendersInlineImageParagraph ()
    lowersCroppedImagesToClippedPdfOps ()
    rendersServerFontRef ()
    serializesDocumentModel ()
    serializesDocumentDrawingBlocks ()
    serializesDocumentSections ()
    rendersStructuralSectionRunningContentText ()
    rendersInitialRunningContentFromDocumentModel ()
    positionedExcludeFlowReservesSpace ()
    laysOutColspanFromLogicalColumns ()
    laysOutRowsWithActiveRowspans ()
    supportsTableLayoutPolicyCallbacks ()
    tableHeadersRepeatAtPageBreaks ()
    oversizedUnsplittableRowsDoNotLoop ()
    pageFootnotesReserveBottomSpace ()
    positionedZIndexOrdersPageContent ()
    0
