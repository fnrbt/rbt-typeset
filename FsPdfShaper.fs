/// FsPdf-based text shaper implementation
/// Provides kerning-aware text shaping using FsPdf's TrueType parsing
namespace Rbt.Typeset.Shaping

open Rbt.Typeset
open Rbt.Pdf

/// FsPdf-based shaper using TrueType font data
/// Supports kerning pairs from GPOS table
type FsPdfShaper(fonts: Map<string, Font.TrueTypeFont>) =

    /// Get a font by name, raising if not found
    let getFont name =
        match fonts.TryFind name with
        | Some f -> f
        | None -> failwithf "Font '%s' not found. Available fonts: %s" name (fonts |> Map.keys |> String.concat ", ")

    /// Convert font units to points
    let toPoints (font: Font.TrueTypeFont) (fontSize: float<pt>) (fontUnits: int) : float<pt> =
        float fontUnits / float font.UnitsPerEm * fontSize

    interface IShaper with
        member _.Shape text fontName fontSize =
            let font = getFont fontName
            if text.Length = 0 then
                { Text = text
                  Glyphs = [||]
                  TotalAdvance = 0.0<pt>
                  Direction = LeftToRight
                  FontName = fontName
                  FontSize = fontSize
                  Ascender = toPoints font fontSize font.Ascender
                  Descender = toPoints font fontSize (-font.Descender)
                  HorizontalScale = 1.0 }
            else
                // Get glyph advances with kerning
                let advances = Font.getGlyphAdvances font text

                // Convert to ShapedGlyph array
                let glyphs =
                    advances
                    |> Array.mapi (fun i (glyphId, advanceFu) ->
                        { GlyphId = glyphId
                          Advance = toPoints font fontSize advanceFu
                          XOffset = 0.0<pt>
                          YOffset = 0.0<pt>
                          Cluster = i })

                let totalAdvance = glyphs |> Array.sumBy (fun g -> g.Advance)

                { Text = text
                  Glyphs = glyphs
                  TotalAdvance = totalAdvance
                  Direction = LeftToRight
                  FontName = fontName
                  FontSize = fontSize
                  Ascender = toPoints font fontSize font.Ascender
                  Descender = toPoints font fontSize (-font.Descender)
                  HorizontalScale = 1.0 }

        member _.GetMetrics fontName fontSize =
            let font = getFont fontName
            let spaceGlyph = Font.getGlyphId font (int ' ')
            let spaceWidth =
                if spaceGlyph < font.GlyphWidths.Length then
                    toPoints font fontSize font.GlyphWidths.[spaceGlyph]
                else
                    fontSize * 0.25  // Fallback: quarter em

            { FontName = fontName
              FontSize = fontSize
              Ascender = toPoints font fontSize font.Ascender
              Descender = toPoints font fontSize (-font.Descender)
              LineHeight = toPoints font fontSize (font.Ascender - font.Descender)
              SpaceWidth = spaceWidth
              EmWidth = fontSize }

        member _.MeasureWidth text fontName fontSize =
            let font = getFont fontName
            let widthFu = Font.getTextWidthWithKerning font text
            toPoints font fontSize widthFu

/// Module for creating shapers
module Shaper =
    /// Create a shaper from a map of font name to font file path
    let fromFiles (fontPaths: Map<string, string>) : IShaper =
        let fonts =
            fontPaths
            |> Map.map (fun _ path -> Font.loadTrueType path)
        FsPdfShaper(fonts) :> IShaper

    /// Create a shaper from a map of font name to font data bytes
    let fromBytes (fontData: Map<string, byte[]>) : IShaper =
        let fonts =
            fontData
            |> Map.map (fun _ data -> Font.parseTrueType data)
        FsPdfShaper(fonts) :> IShaper

    /// Create a shaper from pre-parsed fonts
    let fromFonts (fonts: Map<string, Font.TrueTypeFont>) : IShaper =
        FsPdfShaper(fonts) :> IShaper

    /// Add a font to an existing shaper (returns new shaper)
    /// Note: This requires re-creating the shaper with all fonts
    let addFont (name: string) (path: string) (shaper: FsPdfShaper) : FsPdfShaper =
        failwith "addFont not implemented - create new shaper with all fonts"
