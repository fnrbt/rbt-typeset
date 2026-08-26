/// Deterministic binary serialization format for Typeset document payloads.
namespace Rbt.Typeset.Wire

open System
open System.IO
open System.Text

[<Measure>] type upt

type Length = int64<upt>

type Color = { R: byte; G: byte; B: byte; A: byte }

type AssetKind =
    | Png
    | Jpeg
    | Gif
    | Font
    | FontRef

type Asset = {
    Id: string
    Kind: AssetKind
    Data: byte[]
}

type Decoration =
    | NoDecoration
    | Underline
    | Strikethrough
    | UnderlineStrikethrough

type TextStyle = {
    FontName: string
    FontSize: Length
    Bold: bool
    Italic: bool
    Color: Color
    Background: Color option
    Decoration: Decoration
    UnderlineOffset: Length
    UnderlineThickness: Length
    StrikethroughOffset: Length
    StrikethroughThickness: Length
    BaselineShift: Length
    Leading: Length option
    LineHeightMultiplier: float option
}

type ImageCrop = { Left: int64; Top: int64; Right: int64; Bottom: int64 }

type Inline =
    | Text of text: string * style: TextStyle
    | InlineImage of assetId: string * width: Length * height: Length
    | InlineCroppedImage of assetId: string * crop: ImageCrop * width: Length * height: Length
    | PageNumberText of fallback: string * style: TextStyle
    | PageCountText of fallback: string * style: TextStyle

type Alignment =
    | Left
    | Center
    | Right
    | Justify

type Paragraph = {
    Style: TextStyle
    Alignment: Alignment
    SpaceBefore: Length
    SpaceAfter: Length
    Background: Color option
    LeftIndent: Length
    RightIndent: Length
    FirstLineIndent: Length
    KeepWithNext: bool
    KeepTogether: bool
    Inlines: Inline list
}

type StrokeStyle = {
    Color: Color
    Width: Length
    Dash: Length list
    DashOffset: Length
}

type CellStyle = {
    Text: TextStyle
    Alignment: Alignment
    VerticalAlignment: VerticalAlignment
    Background: Color option
    BorderTop: StrokeStyle option
    BorderRight: StrokeStyle option
    BorderBottom: StrokeStyle option
    BorderLeft: StrokeStyle option
    PaddingTop: Length
    PaddingRight: Length
    PaddingBottom: Length
    PaddingLeft: Length
}

and VerticalAlignment =
    | Top
    | Middle
    | Bottom

type TableCell = {
    Style: CellStyle
    ColSpan: int
    RowSpan: int
    Blocks: Block list
}

and TableRow = {
    Cells: TableCell list
    MinHeight: Length option
    CanSplit: bool
}

and TableColumn = {
    Width: Length
    Alignment: Alignment
}

and Table = {
    Columns: TableColumn list
    SpaceBefore: Length
    SpaceAfter: Length
    HeaderRows: TableRow list
    BodyRows: TableRow list
    FooterRows: TableRow list
}

and Point = { X: Length; Y: Length }

and Rect = { X: Length; Y: Length; Width: Length; Height: Length }

and PathSegment =
    | MoveTo of Point
    | LineTo of Point
    | CubicTo of control1: Point * control2: Point * point: Point
    | ClosePath

and FillRule =
    | NonZero
    | EvenOdd

and DrawingCommand =
    | FillRect of color: Color * rect: Rect
    | StrokeRect of style: StrokeStyle * rect: Rect
    | FillPath of color: Color * fillRule: FillRule * path: PathSegment list
    | StrokePath of style: StrokeStyle * path: PathSegment list
    | DrawImage of assetId: string * rect: Rect
    | DrawCroppedImage of assetId: string * crop: ImageCrop * rect: Rect
    | SaveState
    | RestoreState
    | Transform of a: int64 * b: int64 * c: int64 * d: int64 * e: Length * f: Length

and DrawingBlock = {
    Width: Length
    Height: Length
    Commands: DrawingCommand list
}

and PlacementReference =
    | Page
    | ContentBox

and FlowBehavior =
    | Overlay
    | BehindFlow
    | ExcludeFlow of side: WrapSide * margin: Padding

and WrapSide =
    | WrapLeft
    | WrapRight

and Padding = {
    Top: Length
    Right: Length
    Bottom: Length
    Left: Length
}

and PositionedBlock = {
    Reference: PlacementReference
    OffsetX: Length
    OffsetY: Length
    Width: Length
    Height: Length
    Flow: FlowBehavior
    ZIndex: int option
    Blocks: Block list
}

and Block =
    | Paragraph of Paragraph
    | Table of Table
    | ImageBlock of assetId: string * width: Length * height: Length
    | CroppedImageBlock of assetId: string * crop: ImageCrop * width: Length * height: Length
    | DrawingBlock of DrawingBlock
    | PageBreak
    | SetRunningContent of target: RunningContentTarget * distance: Length * blocks: Block list
    | PlacedBlock of rect: Rect * blocks: Block list
    | PageFootnote of blocks: Block list
    | PositionedBlock of PositionedBlock
    /// Deterministic payload transition lowered from generic document sections; not a public authoring primitive.
    | SetPageGeometry of Page
    /// Deterministic payload transition lowered from generic page-number restart intent.
    | ResetPageNumber of int

and RunningContentTarget =
    | Header
    | Footer
    | FirstPageHeader
    | FirstPageFooter
    | EvenPageHeader
    | EvenPageFooter

and Page = {
    Width: Length
    Height: Length
    MarginTop: Length
    MarginRight: Length
    MarginBottom: Length
    MarginLeft: Length
    HeaderDistance: Length
    FooterDistance: Length
    HeaderBlocks: Block list
    FooterBlocks: Block list
    FirstPageHeaderBlocks: Block list
    FirstPageFooterBlocks: Block list
    EvenPageHeaderBlocks: Block list
    EvenPageFooterBlocks: Block list
}

type Document = {
    Version: int
    Page: Page
    Assets: Asset list
    Blocks: Block list
}

module Length =
    let private scale = 1000.0
    let ofPoints (points: float) : Length = int64 (Math.Round(points * scale, MidpointRounding.AwayFromZero)) * 1L<upt>
    let toPoints (value: Length) = float (int64 value) / scale

module Color =
    let rgba r g b a = { R = byte r; G = byte g; B = byte b; A = byte a }
    let rgb r g b = rgba r g b 255

module ImageCrop =
    let private scale = 1000000.0
    let ofFractions left top right bottom : ImageCrop = {
        Left = int64 (Math.Round(max 0.0 (min 0.999 left) * scale, MidpointRounding.AwayFromZero))
        Top = int64 (Math.Round(max 0.0 (min 0.999 top) * scale, MidpointRounding.AwayFromZero))
        Right = int64 (Math.Round(max 0.0 (min 0.999 right) * scale, MidpointRounding.AwayFromZero))
        Bottom = int64 (Math.Round(max 0.0 (min 0.999 bottom) * scale, MidpointRounding.AwayFromZero))
    }

module Defaults =
    let page = {
        Width = Length.ofPoints 595.0
        Height = Length.ofPoints 842.0
        MarginTop = Length.ofPoints 72.0
        MarginRight = Length.ofPoints 72.0
        MarginBottom = Length.ofPoints 72.0
        MarginLeft = Length.ofPoints 72.0
        HeaderDistance = Length.ofPoints 36.0
        FooterDistance = Length.ofPoints 36.0
        HeaderBlocks = []
        FooterBlocks = []
        FirstPageHeaderBlocks = []
        FirstPageFooterBlocks = []
        EvenPageHeaderBlocks = []
        EvenPageFooterBlocks = []
    }

    let textStyle = {
        FontName = "Helvetica"
        FontSize = Length.ofPoints 11.0
        Bold = false
        Italic = false
        Color = Color.rgb 0 0 0
        Background = None
        Decoration = NoDecoration
        UnderlineOffset = Length.ofPoints -2.0
        UnderlineThickness = Length.ofPoints 0.5
        StrikethroughOffset = Length.ofPoints 3.0
        StrikethroughThickness = Length.ofPoints 0.5
        BaselineShift = Length.ofPoints 0.0
        Leading = None
        LineHeightMultiplier = None
    }

    let stroke color width = { Color = color; Width = width; Dash = []; DashOffset = 0L<upt> }

    let cellStyle = {
        Text = textStyle
        Alignment = Left
        VerticalAlignment = Top
        Background = None
        BorderTop = None
        BorderRight = None
        BorderBottom = None
        BorderLeft = None
        PaddingTop = Length.ofPoints 4.0
        PaddingRight = Length.ofPoints 4.0
        PaddingBottom = Length.ofPoints 4.0
        PaddingLeft = Length.ofPoints 4.0
    }

module Codec =
    let private magic = Encoding.ASCII.GetBytes("TSETWIRE")
    let private formatVersion = 26

    type private Writer() =
        let stream = new MemoryStream()
        member _.Byte(value: int) = stream.WriteByte(byte value)
        member _.Bool(value: bool) = stream.WriteByte(if value then 1uy else 0uy)
        member _.Int32(value: int) =
            stream.WriteByte(byte ((value >>> 24) &&& 0xff))
            stream.WriteByte(byte ((value >>> 16) &&& 0xff))
            stream.WriteByte(byte ((value >>> 8) &&& 0xff))
            stream.WriteByte(byte (value &&& 0xff))
        member _.Int64(value: int64) =
            for shift in [56; 48; 40; 32; 24; 16; 8; 0] do
                stream.WriteByte(byte ((value >>> shift) &&& 0xffL))
        member this.Float64(value: float) = this.Int64(BitConverter.DoubleToInt64Bits value)
        member this.Length(value: Length) = this.Int64(int64 value)
        member this.String(value: string) =
            let bytes = Encoding.UTF8.GetBytes(value)
            this.Int32(bytes.Length)
            stream.Write(bytes, 0, bytes.Length)
        member this.Bytes(bytes: byte[]) =
            this.Int32(bytes.Length)
            stream.Write(bytes, 0, bytes.Length)
        member _.ToArray() = stream.ToArray()

    let private invalidData message = raise (InvalidDataException message)

    type private Reader(bytes: byte[]) =
        let mutable offset = 0
        member _.Byte() =
            if offset >= bytes.Length then invalidData "Unexpected end of Typeset wire payload"
            let value = int bytes.[offset]
            offset <- offset + 1
            value
        member this.Bool() =
            match this.Byte() with
            | 0 -> false
            | 1 -> true
            | value -> invalidData (sprintf "Invalid bool tag %d" value)
        member _.Int32() =
            if offset + 4 > bytes.Length then invalidData "Unexpected end of Typeset wire payload"
            let value =
                (int bytes.[offset] <<< 24) |||
                (int bytes.[offset + 1] <<< 16) |||
                (int bytes.[offset + 2] <<< 8) |||
                int bytes.[offset + 3]
            offset <- offset + 4
            value
        member _.Int64() =
            if offset + 8 > bytes.Length then invalidData "Unexpected end of Typeset wire payload"
            let mutable value = 0L
            for i in 0 .. 7 do value <- (value <<< 8) ||| int64 bytes.[offset + i]
            offset <- offset + 8
            value
        member this.Float64() = BitConverter.Int64BitsToDouble(this.Int64())
        member this.Length() : Length = this.Int64() * 1L<upt>
        member this.String() =
            let len = this.Int32()
            if len < 0 || offset + len > bytes.Length then invalidData "Invalid Typeset wire string length"
            let value = Encoding.UTF8.GetString(bytes, offset, len)
            offset <- offset + len
            value
        member this.Bytes() =
            let len = this.Int32()
            if len < 0 || offset + len > bytes.Length then invalidData "Invalid Typeset wire byte array length"
            let value = Array.zeroCreate<byte> len
            Buffer.BlockCopy(bytes, offset, value, 0, len)
            offset <- offset + len
            value
        member _.Done = offset = bytes.Length

    let private invalidTag name value = invalidData (sprintf "Invalid %s tag %d" name value)

    let private writeList (w: Writer) write items =
        w.Int32(List.length items)
        items |> List.iter write

    let private readList (r: Reader) read =
        let count = r.Int32()
        if count < 0 then invalidData "Invalid negative Typeset wire list length"
        [ for _ in 1 .. count -> read () ]

    let private writeOption (w: Writer) write value =
        match value with
        | None -> w.Byte 0
        | Some v -> w.Byte 1; write v

    let private readOption (r: Reader) read =
        match r.Byte() with
        | 0 -> None
        | 1 -> Some (read ())
        | value -> invalidTag "option" value

    let private writeColor (w: Writer) (color: Color) =
        w.Byte(int color.R); w.Byte(int color.G); w.Byte(int color.B); w.Byte(int color.A)

    let private readColor (r: Reader) : Color =
        { R = byte (r.Byte()); G = byte (r.Byte()); B = byte (r.Byte()); A = byte (r.Byte()) }

    let private assetKindTag = function Png -> 1 | Jpeg -> 2 | Font -> 3 | FontRef -> 4 | Gif -> 5
    let private assetKindOfTag = function 1 -> Png | 2 -> Jpeg | 3 -> Font | 4 -> FontRef | 5 -> Gif | value -> invalidTag "asset kind" value
    let private decorationTag = function NoDecoration -> 0 | Underline -> 1 | Strikethrough -> 2 | UnderlineStrikethrough -> 3
    let private decorationOfTag = function 0 -> NoDecoration | 1 -> Underline | 2 -> Strikethrough | 3 -> UnderlineStrikethrough | value -> invalidTag "decoration" value
    let private alignmentTag = function Left -> 0 | Center -> 1 | Right -> 2 | Justify -> 3
    let private alignmentOfTag = function 0 -> Left | 1 -> Center | 2 -> Right | 3 -> Justify | value -> invalidTag "alignment" value
    let private verticalAlignmentTag = function Top -> 0 | Middle -> 1 | Bottom -> 2
    let private verticalAlignmentOfTag = function 0 -> Top | 1 -> Middle | 2 -> Bottom | value -> invalidTag "vertical alignment" value
    let private fillRuleTag = function NonZero -> 0 | EvenOdd -> 1
    let private fillRuleOfTag = function 0 -> NonZero | 1 -> EvenOdd | value -> invalidTag "fill rule" value
    let private runningContentTargetTag = function Header -> 1 | Footer -> 2 | FirstPageHeader -> 3 | FirstPageFooter -> 4 | EvenPageHeader -> 5 | EvenPageFooter -> 6
    let private runningContentTargetOfTag = function 1 -> Header | 2 -> Footer | 3 -> FirstPageHeader | 4 -> FirstPageFooter | 5 -> EvenPageHeader | 6 -> EvenPageFooter | value -> invalidTag "running content target" value
    let private placementReferenceTag = function Page -> 1 | ContentBox -> 2
    let private placementReferenceOfTag = function 1 -> Page | 2 -> ContentBox | value -> invalidTag "placement reference" value
    let private wrapSideTag = function WrapLeft -> 1 | WrapRight -> 2
    let private wrapSideOfTag = function 1 -> WrapLeft | 2 -> WrapRight | value -> invalidTag "wrap side" value

    let private writePadding (w: Writer) (padding: Padding) =
        w.Length padding.Top; w.Length padding.Right; w.Length padding.Bottom; w.Length padding.Left

    let private readPadding (r: Reader) : Padding =
        { Top = r.Length(); Right = r.Length(); Bottom = r.Length(); Left = r.Length() }

    let private writeFlowBehavior (w: Writer) = function
        | Overlay -> w.Byte 1
        | BehindFlow -> w.Byte 2
        | ExcludeFlow (side, margin) -> w.Byte 3; w.Byte(wrapSideTag side); writePadding w margin

    let private readFlowBehavior (r: Reader) : FlowBehavior =
        match r.Byte() with
        | 1 -> Overlay
        | 2 -> BehindFlow
        | 3 -> ExcludeFlow (wrapSideOfTag (r.Byte()), readPadding r)
        | value -> invalidTag "flow behavior" value

    let private writeAsset (w: Writer) (asset: Asset) =
        w.String asset.Id; w.Byte(assetKindTag asset.Kind); w.Bytes asset.Data

    let private readAsset (r: Reader) : Asset = { Id = r.String(); Kind = assetKindOfTag (r.Byte()); Data = r.Bytes() }

    let rec private writePage (w: Writer) (page: Page) =
        w.Length page.Width; w.Length page.Height; w.Length page.MarginTop; w.Length page.MarginRight; w.Length page.MarginBottom; w.Length page.MarginLeft
        w.Length page.HeaderDistance; w.Length page.FooterDistance
        writeList w (writeBlock w) page.HeaderBlocks
        writeList w (writeBlock w) page.FooterBlocks
        writeList w (writeBlock w) page.FirstPageHeaderBlocks
        writeList w (writeBlock w) page.FirstPageFooterBlocks
        writeList w (writeBlock w) page.EvenPageHeaderBlocks
        writeList w (writeBlock w) page.EvenPageFooterBlocks

    and private readPage (r: Reader) : Page = {
        Width = r.Length(); Height = r.Length(); MarginTop = r.Length(); MarginRight = r.Length(); MarginBottom = r.Length(); MarginLeft = r.Length()
        HeaderDistance = r.Length()
        FooterDistance = r.Length()
        HeaderBlocks = readList r (fun () -> readBlock r)
        FooterBlocks = readList r (fun () -> readBlock r)
        FirstPageHeaderBlocks = readList r (fun () -> readBlock r)
        FirstPageFooterBlocks = readList r (fun () -> readBlock r)
        EvenPageHeaderBlocks = readList r (fun () -> readBlock r)
        EvenPageFooterBlocks = readList r (fun () -> readBlock r)
    }

    and private writeTextStyle (w: Writer) (style: TextStyle) =
        w.String style.FontName; w.Length style.FontSize; w.Bool style.Bold; w.Bool style.Italic
        writeColor w style.Color
        writeOption w (writeColor w) style.Background
        w.Byte(decorationTag style.Decoration)
        w.Length style.UnderlineOffset; w.Length style.UnderlineThickness; w.Length style.StrikethroughOffset; w.Length style.StrikethroughThickness
        w.Length style.BaselineShift
        writeOption w w.Length style.Leading
        writeOption w w.Float64 style.LineHeightMultiplier

    and private readTextStyle (r: Reader) : TextStyle = {
        FontName = r.String(); FontSize = r.Length(); Bold = r.Bool(); Italic = r.Bool()
        Color = readColor r
        Background = readOption r (fun () -> readColor r)
        Decoration = decorationOfTag (r.Byte())
        UnderlineOffset = r.Length()
        UnderlineThickness = r.Length()
        StrikethroughOffset = r.Length()
        StrikethroughThickness = r.Length()
        BaselineShift = r.Length()
        Leading = readOption r (fun () -> r.Length())
        LineHeightMultiplier = readOption r (fun () -> r.Float64())
    }

    and private writeInline (w: Writer) (inlineValue: Inline) =
        match inlineValue with
        | Text (text, style) -> w.Byte 1; w.String text; writeTextStyle w style
        | InlineImage (assetId, width, height) -> w.Byte 2; w.String assetId; w.Length width; w.Length height
        | InlineCroppedImage (assetId, crop, width, height) -> w.Byte 3; w.String assetId; writeCrop w crop; w.Length width; w.Length height
        | PageNumberText (fallback, style) -> w.Byte 4; w.String fallback; writeTextStyle w style
        | PageCountText (fallback, style) -> w.Byte 5; w.String fallback; writeTextStyle w style

    and private readInline (r: Reader) : Inline =
        match r.Byte() with
        | 1 -> Text (r.String(), readTextStyle r)
        | 2 -> InlineImage (r.String(), r.Length(), r.Length())
        | 3 -> InlineCroppedImage (r.String(), readCrop r, r.Length(), r.Length())
        | 4 -> PageNumberText (r.String(), readTextStyle r)
        | 5 -> PageCountText (r.String(), readTextStyle r)
        | value -> invalidTag "inline" value

    and private writeParagraph (w: Writer) (para: Paragraph) =
        writeTextStyle w para.Style
        w.Byte(alignmentTag para.Alignment); w.Length para.SpaceBefore; w.Length para.SpaceAfter; writeOption w (writeColor w) para.Background; w.Length para.LeftIndent; w.Length para.RightIndent; w.Length para.FirstLineIndent; w.Bool para.KeepWithNext; w.Bool para.KeepTogether
        writeList w (writeInline w) para.Inlines

    and private readParagraph (r: Reader) : Paragraph = {
        Style = readTextStyle r
        Alignment = alignmentOfTag (r.Byte()); SpaceBefore = r.Length(); SpaceAfter = r.Length(); Background = readOption r (fun () -> readColor r); LeftIndent = r.Length(); RightIndent = r.Length(); FirstLineIndent = r.Length()
        KeepWithNext = r.Bool()
        KeepTogether = r.Bool()
        Inlines = readList r (fun () -> readInline r)
    }

    and private writeStroke (w: Writer) (stroke: StrokeStyle) =
        writeColor w stroke.Color; w.Length stroke.Width; writeList w w.Length stroke.Dash; w.Length stroke.DashOffset

    and private readStroke (r: Reader) : StrokeStyle = { Color = readColor r; Width = r.Length(); Dash = readList r r.Length; DashOffset = r.Length() }

    and private writeCellStyle (w: Writer) (style: CellStyle) =
        writeTextStyle w style.Text
        w.Byte(alignmentTag style.Alignment)
        w.Byte(verticalAlignmentTag style.VerticalAlignment)
        writeOption w (writeColor w) style.Background
        writeOption w (writeStroke w) style.BorderTop
        writeOption w (writeStroke w) style.BorderRight
        writeOption w (writeStroke w) style.BorderBottom
        writeOption w (writeStroke w) style.BorderLeft
        w.Length style.PaddingTop; w.Length style.PaddingRight; w.Length style.PaddingBottom; w.Length style.PaddingLeft

    and private readCellStyle (r: Reader) : CellStyle = {
        Text = readTextStyle r
        Alignment = alignmentOfTag (r.Byte())
        VerticalAlignment = verticalAlignmentOfTag (r.Byte())
        Background = readOption r (fun () -> readColor r)
        BorderTop = readOption r (fun () -> readStroke r)
        BorderRight = readOption r (fun () -> readStroke r)
        BorderBottom = readOption r (fun () -> readStroke r)
        BorderLeft = readOption r (fun () -> readStroke r)
        PaddingTop = r.Length(); PaddingRight = r.Length(); PaddingBottom = r.Length(); PaddingLeft = r.Length()
    }

    and private writeCell (w: Writer) (cell: TableCell) =
        writeCellStyle w cell.Style; w.Int32 cell.ColSpan; w.Int32 cell.RowSpan; writeList w (writeBlock w) cell.Blocks

    and private readCell (r: Reader) : TableCell = { Style = readCellStyle r; ColSpan = max 1 (r.Int32()); RowSpan = max 1 (r.Int32()); Blocks = readList r (fun () -> readBlock r) }

    and private writeRow (w: Writer) (row: TableRow) = w.Bool row.CanSplit; writeOption w w.Length row.MinHeight; writeList w (writeCell w) row.Cells
    and private readRow (r: Reader) : TableRow = { CanSplit = r.Bool(); MinHeight = readOption r (fun () -> r.Length()); Cells = readList r (fun () -> readCell r) }

    and private writeTableColumn (w: Writer) (column: TableColumn) =
        w.Length column.Width; w.Byte(alignmentTag column.Alignment)

    and private readTableColumn (r: Reader) : TableColumn = {
        Width = r.Length()
        Alignment = alignmentOfTag (r.Byte())
    }

    and private writeTable (w: Writer) (table: Table) =
        writeList w (writeTableColumn w) table.Columns
        w.Length table.SpaceBefore; w.Length table.SpaceAfter
        writeList w (writeRow w) table.HeaderRows
        writeList w (writeRow w) table.BodyRows
        writeList w (writeRow w) table.FooterRows

    and private readTable (r: Reader) : Table = {
        Columns = readList r (fun () -> readTableColumn r)
        SpaceBefore = r.Length()
        SpaceAfter = r.Length()
        HeaderRows = readList r (fun () -> readRow r)
        BodyRows = readList r (fun () -> readRow r)
        FooterRows = readList r (fun () -> readRow r)
    }

    and private writePoint (w: Writer) (p: Point) = w.Length p.X; w.Length p.Y
    and private readPoint (r: Reader) : Point = { X = r.Length(); Y = r.Length() }
    and private writeRect (w: Writer) (rect: Rect) = w.Length rect.X; w.Length rect.Y; w.Length rect.Width; w.Length rect.Height
    and private readRect (r: Reader) : Rect = { X = r.Length(); Y = r.Length(); Width = r.Length(); Height = r.Length() }

    and private writeCrop (w: Writer) (crop: ImageCrop) = w.Int64 crop.Left; w.Int64 crop.Top; w.Int64 crop.Right; w.Int64 crop.Bottom
    and private readCrop (r: Reader) : ImageCrop = { Left = r.Int64(); Top = r.Int64(); Right = r.Int64(); Bottom = r.Int64() }

    and private writePathSegment (w: Writer) (segment: PathSegment) =
        match segment with
        | MoveTo p -> w.Byte 1; writePoint w p
        | LineTo p -> w.Byte 2; writePoint w p
        | CubicTo (c1, c2, p) -> w.Byte 3; writePoint w c1; writePoint w c2; writePoint w p
        | ClosePath -> w.Byte 4

    and private readPathSegment (r: Reader) : PathSegment =
        match r.Byte() with
        | 1 -> MoveTo (readPoint r)
        | 2 -> LineTo (readPoint r)
        | 3 -> CubicTo (readPoint r, readPoint r, readPoint r)
        | 4 -> ClosePath
        | value -> invalidTag "path segment" value

    and private writeDrawingCommand (w: Writer) (command: DrawingCommand) =
        match command with
        | FillRect (color, rect) -> w.Byte 1; writeColor w color; writeRect w rect
        | StrokeRect (style, rect) -> w.Byte 2; writeStroke w style; writeRect w rect
        | FillPath (color, fillRule, path) -> w.Byte 3; writeColor w color; w.Byte(fillRuleTag fillRule); writeList w (writePathSegment w) path
        | StrokePath (style, path) -> w.Byte 4; writeStroke w style; writeList w (writePathSegment w) path
        | DrawImage (assetId, rect) -> w.Byte 5; w.String assetId; writeRect w rect
        | SaveState -> w.Byte 6
        | RestoreState -> w.Byte 7
        | Transform (a, b, c, d, e, f) -> w.Byte 8; w.Int64 a; w.Int64 b; w.Int64 c; w.Int64 d; w.Length e; w.Length f
        | DrawCroppedImage (assetId, crop, rect) -> w.Byte 9; w.String assetId; writeCrop w crop; writeRect w rect

    and private readDrawingCommand (r: Reader) : DrawingCommand =
        match r.Byte() with
        | 1 -> FillRect (readColor r, readRect r)
        | 2 -> StrokeRect (readStroke r, readRect r)
        | 3 -> FillPath (readColor r, fillRuleOfTag (r.Byte()), readList r (fun () -> readPathSegment r))
        | 4 -> StrokePath (readStroke r, readList r (fun () -> readPathSegment r))
        | 5 -> DrawImage (r.String(), readRect r)
        | 6 -> SaveState
        | 7 -> RestoreState
        | 8 -> Transform (r.Int64(), r.Int64(), r.Int64(), r.Int64(), r.Length(), r.Length())
        | 9 -> DrawCroppedImage (r.String(), readCrop r, readRect r)
        | value -> invalidTag "drawing command" value

    and private writeDrawingBlock (w: Writer) (block: DrawingBlock) =
        w.Length block.Width; w.Length block.Height; writeList w (writeDrawingCommand w) block.Commands

    and private readDrawingBlock (r: Reader) : DrawingBlock = { Width = r.Length(); Height = r.Length(); Commands = readList r (fun () -> readDrawingCommand r) }

    and private writePositionedBlock (w: Writer) (block: PositionedBlock) =
        w.Byte(placementReferenceTag block.Reference)
        w.Length block.OffsetX; w.Length block.OffsetY; w.Length block.Width; w.Length block.Height
        writeFlowBehavior w block.Flow
        writeOption w w.Int32 block.ZIndex
        writeList w (writeBlock w) block.Blocks

    and private readPositionedBlock (r: Reader) : PositionedBlock = {
        Reference = placementReferenceOfTag (r.Byte())
        OffsetX = r.Length()
        OffsetY = r.Length()
        Width = r.Length()
        Height = r.Length()
        Flow = readFlowBehavior r
        ZIndex = readOption r r.Int32
        Blocks = readList r (fun () -> readBlock r)
    }

    and private writeBlock (w: Writer) (block: Block) =
        match block with
        | Paragraph para -> w.Byte 1; writeParagraph w para
        | Table table -> w.Byte 2; writeTable w table
        | ImageBlock (assetId, width, height) -> w.Byte 3; w.String assetId; w.Length width; w.Length height
        | CroppedImageBlock (assetId, crop, width, height) -> w.Byte 4; w.String assetId; writeCrop w crop; w.Length width; w.Length height
        | DrawingBlock block -> w.Byte 5; writeDrawingBlock w block
        | PageBreak -> w.Byte 6
        | SetRunningContent (target, distance, blocks) -> w.Byte 7; w.Byte(runningContentTargetTag target); w.Length distance; writeList w (writeBlock w) blocks
        | PlacedBlock (rect, blocks) -> w.Byte 8; writeRect w rect; writeList w (writeBlock w) blocks
        | PageFootnote blocks -> w.Byte 9; writeList w (writeBlock w) blocks
        | PositionedBlock block -> w.Byte 10; writePositionedBlock w block
        | SetPageGeometry page -> w.Byte 11; writePage w page
        | ResetPageNumber number -> w.Byte 12; w.Int32 number

    and private readBlock (r: Reader) : Block =
        match r.Byte() with
        | 1 -> Paragraph (readParagraph r)
        | 2 -> Table (readTable r)
        | 3 -> ImageBlock (r.String(), r.Length(), r.Length())
        | 4 -> CroppedImageBlock (r.String(), readCrop r, r.Length(), r.Length())
        | 5 -> DrawingBlock (readDrawingBlock r)
        | 6 -> PageBreak
        | 7 -> SetRunningContent (runningContentTargetOfTag (r.Byte()), r.Length(), readList r (fun () -> readBlock r))
        | 8 -> PlacedBlock (readRect r, readList r (fun () -> readBlock r))
        | 9 -> PageFootnote (readList r (fun () -> readBlock r))
        | 10 -> PositionedBlock (readPositionedBlock r)
        | 11 -> SetPageGeometry (readPage r)
        | 12 -> ResetPageNumber (r.Int32())
        | value -> invalidTag "block" value

    let encode (doc: Document) : byte[] =
        if doc.Version <> formatVersion then invalidArg "doc" (sprintf "Unsupported Typeset wire version %d" doc.Version)
        let w = Writer()
        w.Bytes magic
        w.Int32 formatVersion
        writePage w doc.Page
        doc.Assets |> List.sortBy (fun a -> a.Id) |> writeList w (writeAsset w)
        writeList w (writeBlock w) doc.Blocks
        w.ToArray()

    let decode (bytes: byte[]) : Document =
        let r = Reader(bytes)
        let actualMagic = r.Bytes()
        if actualMagic <> magic then invalidData "Invalid Typeset wire magic"
        let version = r.Int32()
        if version <> formatVersion then invalidData (sprintf "Unsupported Typeset wire version %d" version)
        let doc = {
            Version = version
            Page = readPage r
            Assets = readList r (fun () -> readAsset r)
            Blocks = readList r (fun () -> readBlock r)
        }
        if not r.Done then invalidData "Trailing bytes in Typeset wire payload"
        doc

    let roundtripStable doc =
        let first = encode doc
        let second = decode first |> encode
        first = second
