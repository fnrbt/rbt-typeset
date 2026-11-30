/// Backend-neutral vector drawing commands. Compiled before the box model so a box can
/// carry a drawing (`Content.Drawing`); the PDF backend is in Drawing.fs.
namespace Rbt.Typeset.Drawing

open Rbt.Typeset
open Rbt.Typeset.Boxes
open Rbt.Typeset.Shaping

type Point = {
    X: float<pt>
    Y: float<pt>
}

type Rect = {
    X: float<pt>
    Y: float<pt>
    Width: float<pt>
    Height: float<pt>
}

type LineCap =
    | Butt
    | Round
    | Square

type LineJoin =
    | Miter
    | RoundJoin
    | Bevel

type FillRule =
    | NonZero
    | EvenOdd

type StrokeStyle = {
    Color: Color
    Width: float<pt>
    Cap: LineCap
    Join: LineJoin
    MiterLimit: float
    Dash: float<pt> list
    DashOffset: float<pt>
}

module StrokeStyle =
    let create color width = {
        Color = color
        Width = width
        Cap = Butt
        Join = Miter
        MiterLimit = 10.0
        Dash = []
        DashOffset = 0.0<pt>
    }

type PathSegment =
    | MoveTo of Point
    | LineTo of Point
    | CubicTo of control1: Point * control2: Point * point: Point
    | ClosePath

type Transform = {
    A: float
    B: float
    C: float
    D: float
    E: float<pt>
    F: float<pt>
}

/// Horizontal anchor of a label relative to its x coordinate.
type TextAnchor =
    | AnchorStart
    | AnchorMiddle
    | AnchorEnd

/// Text not yet shaped: layout turns it into `DrawText` (it has the shaper), so markup
/// and other shaper-less producers can label drawings.
type Label = {
    Text: string
    FontName: string
    FontSize: float<pt>
    Color: Color
    X: float<pt>
    Baseline: float<pt>
    Anchor: TextAnchor
}

type DrawCommand =
    | DrawText of run: ShapedRun * style: InlineStyle * x: float<pt> * baseline: float<pt>
    | FillRect of color: Color * rect: Rect
    | StrokeRect of style: StrokeStyle * rect: Rect
    | FillPath of color: Color * fillRule: FillRule * path: PathSegment list
    | StrokePath of style: StrokeStyle * path: PathSegment list
    | DrawImage of name: string * rect: Rect
    | DrawCroppedImage of name: string * crop: ImageCrop * rect: Rect
    | SaveState
    | RestoreState
    | Transform of Transform
    /// Unshaped text; resolved to DrawText during layout. Backends never see it.
    | DrawLabel of Label

module Draw =
    let point x y = { X = x; Y = y }
    let rect x y width height = { X = x; Y = y; Width = width; Height = height }
    let fillRect color x y width height = FillRect (color, rect x y width height)
    let strokeRect style x y width height = StrokeRect (style, rect x y width height)
    let image name x y width height = DrawImage (name, rect x y width height)
    let croppedImage name crop x y width height = DrawCroppedImage (name, crop, rect x y width height)
    /// Box-local commands translated to (x, y), isolated in their own graphics state.
    let placed (x: float<pt>) (y: float<pt>) (commands: DrawCommand list) =
        [ SaveState
          Transform { A = 1.0; B = 0.0; C = 0.0; D = 1.0; E = x; F = y }
          yield! commands
          RestoreState ]
