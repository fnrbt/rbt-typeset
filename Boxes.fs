/// TeX-inspired box model for typesetting
namespace Rbt.Typeset.Boxes

open Rbt.Typeset
open Rbt.Typeset.Shaping

/// Glue represents stretchable/shrinkable space
type Glue = {
    Width: float<pt>
    Stretch: float<pt>
    Shrink: float<pt>
    StretchOrder: int
    ShrinkOrder: int
}

/// Penalty for breaking decisions
type Penalty = {
    Value: float
    Flagged: bool
}

/// Text decoration for inline styling
type InlineDecoration =
    | NoDecoration
    | Underline
    | Strikethrough
    | UnderlineStrikethrough

/// Baseline shift for super/subscript
type InlineBaseline =
    | NormalBaseline
    | BaselineShift of float<pt>

/// Inline text styling (color, decoration, etc.)
type InlineStyle = {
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
    let none = {
        Color = None
        Background = None
        Decoration = NoDecoration
        UnderlineOffset = None
        UnderlineThickness = None
        StrikethroughOffset = None
        StrikethroughThickness = None
        Baseline = NormalBaseline
    }

/// Content types
type Content =
    | Text of run: ShapedRun
    | StyledText of run: ShapedRun * style: InlineStyle
    | Rule
    | Image of name: string
    | CroppedImage of name: string * crop: ImageCrop

type CellVerticalAlign =
    | CellTop
    | CellMiddle
    | CellBottom

/// Box types
[<RequireQualifiedAccess>]
type Box =
    | HBox of items: HItem list * width: float<pt> * height: float<pt> * depth: float<pt>
    | VBox of items: VItem list * width: float<pt> * height: float<pt> * depth: float<pt>
    | Content of content: Content * width: float<pt> * height: float<pt> * depth: float<pt>
    | Kern of width: float<pt>
    /// A styled cell (for tables) with optional background and borders
    | Cell of content: Box * background: Color option * borderTop: BorderStyle option * borderRight: BorderStyle option * borderBottom: BorderStyle option * borderLeft: BorderStyle option * paddingLeft: float<pt> * paddingRight: float<pt> * verticalAlign: CellVerticalAlign
    /// Rotated content (angle in degrees, counterclockwise)
    | Rotated of content: Box * angle: float

and HItem =
    | HItemBox of Box
    | HItemGlue of Glue
    | HItemPenalty of Penalty
    | HItemDiscretionary of preBreak: Box option * postBreak: Box option * noBreak: Box option

/// Which side for margin notes
and MarginSide =
    | LeftMargin
    | RightMargin

/// Float position (top or bottom of page)
and FloatPosition =
    | FloatTop
    | FloatBottom

/// Page number format
and PageNumberFormat =
    | Arabic      // 1, 2, 3
    | Roman       // i, ii, iii
    | RomanUpper  // I, II, III
    | Alpha       // a, b, c
    | AlphaUpper  // A, B, C

and RunningContentTarget =
    | RunningHeader
    | RunningFooter
    | RunningFirstPageHeader
    | RunningFirstPageFooter
    | RunningEvenPageHeader
    | RunningEvenPageFooter

and VItem =
    | VItemBox of Box
    | VItemGlue of Glue
    | VItemPenalty of Penalty
    /// Margin note: content box and which margin to place it in
    | VItemMarginNote of content: Box * side: MarginSide
    /// Float: content box and position (top/bottom of page)
    | VItemFloat of content: Box * position: FloatPosition
    /// Table row with optional header for repetition across page breaks
    /// headerRows: the table header rows to repeat when table continues on a new page
    | VItemTableRow of row: Box * headerRows: Box list * canSplit: bool
    /// Reset page number (takes effect on the next page)
    | VItemResetPageNumber of newNumber: int
    /// Set page number format (takes effect on the next page)
    | VItemSetPageFormat of format: PageNumberFormat
    /// Set page geometry for following content.
    | VItemSetPageGeometry of width: float<pt> * height: float<pt> * marginTop: float<pt> * marginBottom: float<pt> * marginLeft: float<pt> * marginRight: float<pt>
    /// Set or clear running page content from this point in the flow
    | VItemSetRunningContent of target: RunningContentTarget * content: Box option * distance: float<pt>
    | VItemSetRunningContentDynamic of target: RunningContentTarget * height: float<pt> * build: (int -> int -> Box) * distance: float<pt>
    /// Page-positioned content that does not consume flow height.
    | VItemPlaced of content: Box * x: float<pt> * y: float<pt> * zIndex: int option
    /// Page-bottom note content that reserves space on the current page.
    | VItemPageFootnote of content: Box

/// Positioned box
type PositionedBox = {
    Box: Box
    X: float<pt>
    Y: float<pt>
    ZIndex: int option
}

/// Glue helpers
module Glue =
    let zero = { Width = 0.0<pt>; Stretch = 0.0<pt>; Shrink = 0.0<pt>; StretchOrder = 0; ShrinkOrder = 0 }

    let space (fontSize: float<pt>) : Glue =
        { Width = fontSize * 0.333
          Stretch = fontSize * 0.167
          Shrink = fontSize * 0.111
          StretchOrder = 0
          ShrinkOrder = 0 }

    let fixedWidth (width: float<pt>) : Glue = { zero with Width = width }

    let fil = { zero with Stretch = 1.0<pt>; StretchOrder = 1 }
    let fill = { zero with Stretch = 1.0<pt>; StretchOrder = 2 }

    let computeWidth (ratio: float) (order: int) (glue: Glue) : float<pt> =
        if ratio >= 0.0 then
            if glue.StretchOrder = order then glue.Width + glue.Stretch * ratio
            else glue.Width
        else
            if glue.ShrinkOrder = order then glue.Width + glue.Shrink * ratio
            else glue.Width

/// Penalty helpers
module Penalty =
    let zero = { Value = 0.0; Flagged = false }
    let infinity = { Value = System.Double.PositiveInfinity; Flagged = false }
    let negInfinity = { Value = System.Double.NegativeInfinity; Flagged = false }
    let hyphen = { Value = 50.0; Flagged = true }

/// Box helpers
module Box =
    /// Calculate the bounding box of a rotated rectangle
    let private rotatedBounds (w: float<pt>) (h: float<pt>) (angleDeg: float) : float<pt> * float<pt> =
        let angleRad = angleDeg * System.Math.PI / 180.0
        let cosA = abs (cos angleRad)
        let sinA = abs (sin angleRad)
        let newW = w * cosA + h * sinA
        let newH = w * sinA + h * cosA
        (newW, newH)

    let rec width = function
        | Box.HBox (_, w, _, _) -> w
        | Box.VBox (_, w, _, _) -> w
        | Box.Content (_, w, _, _) -> w
        | Box.Kern w -> w
        | Box.Cell (content, _, _, _, _, _, _, _, _) -> width content
        | Box.Rotated (content, angle) ->
            let (w, _) = rotatedBounds (width content) (height content + depth content) angle
            w

    and height = function
        | Box.HBox (_, _, h, _) -> h
        | Box.VBox (_, _, h, _) -> h
        | Box.Content (_, _, h, _) -> h
        | Box.Kern _ -> 0.0<pt>
        | Box.Cell (content, _, _, _, _, _, _, _, _) -> height content
        | Box.Rotated (content, angle) ->
            let (_, h) = rotatedBounds (width content) (height content + depth content) angle
            h

    and depth = function
        | Box.HBox (_, _, _, d) -> d
        | Box.VBox (_, _, _, d) -> d
        | Box.Content (_, _, _, d) -> d
        | Box.Kern _ -> 0.0<pt>
        | Box.Cell (content, _, _, _, _, _, _, _, _) -> depth content
        | Box.Rotated _ -> 0.0<pt>  // Rotated boxes have no depth (all in height)

    let totalHeight box = height box + depth box

    let text (run: ShapedRun) : Box =
        Box.Content (Text run, run.TotalAdvance, run.Ascender, run.Descender)

    let styledText (style: InlineStyle) (run: ShapedRun) : Box =
        Box.Content (StyledText (run, style), run.TotalAdvance, run.Ascender, run.Descender)

    let hrule (width: float<pt>) (thickness: float<pt>) : Box =
        Box.Content (Rule, width, thickness, 0.0<pt>)

    let vrule (thickness: float<pt>) (height: float<pt>) : Box =
        Box.Content (Rule, thickness, height, 0.0<pt>)

    let image (name: string) (width: float<pt>) (height: float<pt>) : Box =
        Box.Content (Image name, width, height, 0.0<pt>)

    let croppedImage (name: string) (crop: ImageCrop) (width: float<pt>) (height: float<pt>) : Box =
        Box.Content (CroppedImage (name, crop), width, height, 0.0<pt>)

    /// Create a styled cell with background color and borders
    let cell (background: Color option) (borderTop: BorderStyle option) (borderRight: BorderStyle option) (borderBottom: BorderStyle option) (borderLeft: BorderStyle option) (paddingLeft: float<pt>) (paddingRight: float<pt>) (content: Box) : Box =
        Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, paddingRight, CellTop)

    /// Create a styled cell with an explicit vertical alignment
    let cellWithVerticalAlign (verticalAlign: CellVerticalAlign) (background: Color option) (borderTop: BorderStyle option) (borderRight: BorderStyle option) (borderBottom: BorderStyle option) (borderLeft: BorderStyle option) (paddingLeft: float<pt>) (paddingRight: float<pt>) (content: Box) : Box =
        Box.Cell (content, background, borderTop, borderRight, borderBottom, borderLeft, paddingLeft, paddingRight, verticalAlign)

    /// Create a rotated box (angle in degrees, counterclockwise)
    let rotated (angle: float) (content: Box) : Box =
        Box.Rotated (content, angle)

/// HItem helpers
module HItem =
    let width = function
        | HItemBox b -> Box.width b
        | HItemGlue g -> g.Width
        | HItemPenalty _ -> 0.0<pt>
        | HItemDiscretionary (_, _, Some nb) -> Box.width nb
        | HItemDiscretionary _ -> 0.0<pt>

    let height = function
        | HItemBox b -> Box.height b
        | HItemGlue _ -> 0.0<pt>
        | HItemPenalty _ -> 0.0<pt>
        | HItemDiscretionary (_, _, Some nb) -> Box.height nb
        | HItemDiscretionary _ -> 0.0<pt>

    let depth = function
        | HItemBox b -> Box.depth b
        | HItemGlue _ -> 0.0<pt>
        | HItemPenalty _ -> 0.0<pt>
        | HItemDiscretionary (_, _, Some nb) -> Box.depth nb
        | HItemDiscretionary _ -> 0.0<pt>

/// Page number format helpers
module PageNumberFormat =
    /// Format a number in the specified format
    let rec format (fmt: PageNumberFormat) (n: int) : string =
        match fmt with
        | Arabic -> string n
        | Roman ->
            let numerals = [|""; "i"; "ii"; "iii"; "iv"; "v"; "vi"; "vii"; "viii"; "ix"; "x";
                             "xi"; "xii"; "xiii"; "xiv"; "xv"; "xvi"; "xvii"; "xviii"; "xix"; "xx"|]
            if n >= 1 && n <= 20 then numerals.[n] else string n
        | RomanUpper ->
            let roman = format Roman n
            roman.ToUpperInvariant()
        | Alpha ->
            if n >= 1 && n <= 26 then string (char (int 'a' + n - 1)) else string n
        | AlphaUpper ->
            if n >= 1 && n <= 26 then string (char (int 'A' + n - 1)) else string n

/// VItem helpers
module VItem =
    let height = function
        | VItemBox b -> Box.totalHeight b
        | VItemGlue g -> g.Width
        | VItemPenalty _ -> 0.0<pt>
        | VItemMarginNote _ -> 0.0<pt>  // Margin notes don't take space in main flow
        | VItemFloat _ -> 0.0<pt>  // Floats don't take space in main flow
        | VItemTableRow (row, _, _) -> Box.totalHeight row  // Only the row height, headers tracked separately
        | VItemResetPageNumber _ -> 0.0<pt>  // Control items take no space
        | VItemSetPageFormat _
        | VItemSetPageGeometry _ -> 0.0<pt>
        | VItemSetRunningContentDynamic _ -> 0.0<pt>
        | VItemSetRunningContent _ -> 0.0<pt>
        | VItemPlaced _ -> 0.0<pt>
        | VItemPageFootnote _ -> 0.0<pt>

    let width = function
        | VItemBox b -> Box.width b
        | VItemGlue _ -> 0.0<pt>
        | VItemPenalty _ -> 0.0<pt>
        | VItemMarginNote _ -> 0.0<pt>
        | VItemFloat _ -> 0.0<pt>
        | VItemTableRow (row, _, _) -> Box.width row
        | VItemResetPageNumber _ -> 0.0<pt>
        | VItemSetPageFormat _
        | VItemSetPageGeometry _ -> 0.0<pt>
        | VItemSetRunningContentDynamic _ -> 0.0<pt>
        | VItemSetRunningContent _ -> 0.0<pt>
        | VItemPlaced _ -> 0.0<pt>
        | VItemPageFootnote _ -> 0.0<pt>

    /// Get the row box from a table row item
    let rowBox = function
        | VItemTableRow (row, _, _) -> Some row
        | _ -> None

    /// Get the header boxes from a table row item
    let headerBoxes = function
        | VItemTableRow (_, headers, _) -> headers
        | _ -> []
