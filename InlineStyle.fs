/// Inline text styling shared by boxes and drawing commands.
namespace Rbt.Typeset.Boxes

open Rbt.Typeset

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
