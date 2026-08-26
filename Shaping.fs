/// Text shaping abstraction layer
/// Designed to support future HarfBuzz-style complex script shaping
namespace Rbt.Typeset.Shaping

open Rbt.Typeset

/// Text direction for layout
type Direction =
    | LeftToRight
    | RightToLeft
    // Future: TopToBottom for vertical scripts

/// A single positioned glyph after shaping
/// Note: One Unicode character may produce multiple glyphs (ligatures split)
/// or multiple characters may produce one glyph (fi ligature)
type ShapedGlyph = {
    /// Glyph ID in the font
    GlyphId: int
    /// Horizontal advance to next glyph position
    Advance: float<pt>
    /// Horizontal offset from baseline position (for kerning, positioning)
    XOffset: float<pt>
    /// Vertical offset from baseline (for diacritics, superscripts)
    YOffset: float<pt>
    /// Index into original string - used for cursor positioning
    /// Multiple glyphs may have same cluster (ligature)
    /// Or cluster may skip values (many-to-many shaping)
    Cluster: int
}

/// A run of shaped text - contiguous text with same font/size/direction
type ShapedRun = {
    /// Original text that was shaped
    Text: string
    /// The positioned glyphs
    Glyphs: ShapedGlyph array
    /// Total horizontal advance of all glyphs
    TotalAdvance: float<pt>
    /// Text direction
    Direction: Direction
    /// Font name used
    FontName: string
    /// Font size in points
    FontSize: float<pt>
    /// Ascender height above baseline
    Ascender: float<pt>
    /// Descender depth below baseline (as positive value)
    Descender: float<pt>
    /// Horizontal scale factor for font expansion (1.0 = normal, 1.02 = 2% wider)
    HorizontalScale: float
}

/// Font metrics for a specific font/size combination
type FontMetrics = {
    /// Font name
    FontName: string
    /// Font size in points
    FontSize: float<pt>
    /// Height above baseline
    Ascender: float<pt>
    /// Depth below baseline (positive value)
    Descender: float<pt>
    /// Recommended metric line height for one line of text
    LineHeight: float<pt>
    /// Width of a space character
    SpaceWidth: float<pt>
    /// Width of an em (typically equals font size)
    EmWidth: float<pt>
}

/// Text shaping interface - abstraction over shaping implementations
/// This design allows swapping in HarfBuzz-style shaping later
type IShaper =
    /// Shape a string of text into positioned glyphs
    abstract Shape: text:string -> fontName:string -> fontSize:float<pt> -> ShapedRun

    /// Get font metrics for a specific font/size
    abstract GetMetrics: fontName:string -> fontSize:float<pt> -> FontMetrics

    /// Measure text width without full shaping (faster for simple cases)
    abstract MeasureWidth: text:string -> fontName:string -> fontSize:float<pt> -> float<pt>

/// Module for working with shaped runs
module ShapedRun =
    /// Get the height of a shaped run (ascender)
    let height (run: ShapedRun) = run.Ascender

    /// Get the depth of a shaped run (descender)
    let depth (run: ShapedRun) = run.Descender

    /// Get total line height
    let lineHeight (run: ShapedRun) = run.Ascender + run.Descender

    /// Find the glyph index at a given x position
    /// Returns the cluster index (position in original string)
    let hitTest (x: float<pt>) (run: ShapedRun) : int =
        match run.Direction with
        | LeftToRight ->
            let mutable pos = 0.0<pt>
            let mutable result = 0
            for i in 0 .. run.Glyphs.Length - 1 do
                let glyph = run.Glyphs.[i]
                let midpoint = pos + glyph.Advance / 2.0
                if x > midpoint then
                    result <- glyph.Cluster + 1
                pos <- pos + glyph.Advance
            result
        | RightToLeft ->
            // For RTL, glyphs are stored in visual order but clusters in logical
            let mutable pos = run.TotalAdvance
            let mutable result = 0
            for i in 0 .. run.Glyphs.Length - 1 do
                let glyph = run.Glyphs.[i]
                pos <- pos - glyph.Advance
                let midpoint = pos + glyph.Advance / 2.0
                if x < midpoint then
                    result <- glyph.Cluster + 1
            result

    /// Get x position for a given cluster (string index)
    let clusterPosition (cluster: int) (run: ShapedRun) : float<pt> =
        match run.Direction with
        | LeftToRight ->
            let mutable pos = 0.0<pt>
            for glyph in run.Glyphs do
                if glyph.Cluster < cluster then
                    pos <- pos + glyph.Advance
            pos
        | RightToLeft ->
            let mutable pos = run.TotalAdvance
            for glyph in run.Glyphs do
                if glyph.Cluster >= cluster then
                    pos <- pos - glyph.Advance
            pos

    /// Split a shaped run at a cluster boundary
    /// Returns (before, after) where before ends at cluster and after starts at cluster
    let splitAt (cluster: int) (run: ShapedRun) : ShapedRun * ShapedRun =
        let beforeGlyphs = run.Glyphs |> Array.filter (fun g -> g.Cluster < cluster)
        let afterGlyphs = run.Glyphs |> Array.filter (fun g -> g.Cluster >= cluster)
        let beforeAdvance = beforeGlyphs |> Array.sumBy (fun g -> g.Advance)
        let afterAdvance = afterGlyphs |> Array.sumBy (fun g -> g.Advance)
        let beforeText = if cluster < run.Text.Length then run.Text.Substring(0, cluster) else run.Text
        let afterText = if cluster < run.Text.Length then run.Text.Substring(cluster) else ""
        { run with Text = beforeText; Glyphs = beforeGlyphs; TotalAdvance = beforeAdvance },
        { run with Text = afterText; Glyphs = afterGlyphs; TotalAdvance = afterAdvance }

/// Break opportunities in text
type BreakOpportunity =
    /// Mandatory break (newline character)
    | MandatoryBreak
    /// Allowed break (space, soft hyphen)
    | AllowedBreak
    /// Allowed with hyphen insertion
    | HyphenationBreak
    /// No break allowed here
    | NoBreak

/// Interface for finding break opportunities in text
type IBreakFinder =
    /// Find break opportunities in a string
    /// Returns array parallel to string indicating break opportunity after each char
    abstract FindBreaks: text:string -> BreakOpportunity array

/// Simple break finder for Latin scripts
/// Allows breaks after spaces and explicit hyphens
type SimpleBreakFinder() =
    interface IBreakFinder with
        member _.FindBreaks(text: string) =
            text
            |> Seq.mapi (fun i c ->
                match c with
                | '\n' | '\r' -> MandatoryBreak
                | ' ' | '\t' -> AllowedBreak
                | '-' when i < text.Length - 1 -> AllowedBreak  // Don't break at trailing hyphen
                | '\u00AD' -> HyphenationBreak  // Soft hyphen
                | _ -> NoBreak)
            |> Array.ofSeq
