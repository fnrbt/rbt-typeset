/// Native text shaper using Shaper library
/// Provides full OpenType shaping with GSUB (ligatures) and GPOS (kerning)
namespace Rbt.Typeset.Shaping

open Rbt.Typeset
module Api = global.Rbt.Shaper.Shaper

/// Native shaper using Shaper for OpenType shaping
/// Supports ligatures (GSUB) and kerning (GPOS)
type NativeShaper(fonts: Map<string, Api.ParsedFont>) =

    /// Get a font by name, raising if not found
    let getFont name =
        match fonts.TryFind name with
        | Some f -> f
        | None -> failwithf "Font '%s' not found. Available fonts: %s" name (fonts |> Map.keys |> String.concat ", ")

    /// Convert font units to points
    let toPoints (font: Api.ParsedFont) (fontSize: float<pt>) (fontUnits: int) : float<pt> =
        float fontUnits / float font.UnitsPerEm * fontSize

    interface IShaper with
        member _.Shape text fontName fontSize =
            let font = getFont fontName
            if text.Length = 0 then
                { Text = text
                  Glyphs = [||]
                  TotalAdvance = 0.0<pt>
                  Direction = Direction.LeftToRight
                  FontName = fontName
                  FontSize = fontSize
                  Ascender = toPoints font fontSize font.Ascender
                  Descender = toPoints font fontSize (-font.Descender)
                  HorizontalScale = 1.0 }
            else
                // Shape using Shaper
                let run = Api.shape font Api.ShaperConfig.defaults text

                // Convert to ShapedGlyph array
                let glyphs =
                    run.Glyphs
                    |> Array.map (fun g ->
                        { GlyphId = g.GlyphId
                          Advance = toPoints font fontSize g.XAdvance
                          XOffset = toPoints font fontSize g.XOffset
                          YOffset = toPoints font fontSize g.YOffset
                          Cluster = g.Cluster })

                let totalAdvance = toPoints font fontSize run.TotalXAdvance

                let direction =
                    match run.Direction with
                    | Api.TextDirection.LeftToRight -> Direction.LeftToRight
                    | Api.TextDirection.RightToLeft -> Direction.RightToLeft

                { Text = text
                  Glyphs = glyphs
                  TotalAdvance = totalAdvance
                  Direction = direction
                  FontName = fontName
                  FontSize = fontSize
                  Ascender = toPoints font fontSize font.Ascender
                  Descender = toPoints font fontSize (-font.Descender)
                  HorizontalScale = 1.0 }

        member _.GetMetrics fontName fontSize =
            let font = getFont fontName
            let metrics = Api.getMetrics font

            // Get space width
            let spaceGlyph = global.Rbt.Shaper.OpenType.Types.CmapLookup.lookup font.Cmap (int ' ')
            let spaceWidth =
                if spaceGlyph > 0 && spaceGlyph < font.GlyphWidths.Length then
                    toPoints font fontSize font.GlyphWidths.[spaceGlyph]
                else
                    fontSize * 0.25  // Fallback: quarter em

            { FontName = fontName
              FontSize = fontSize
              Ascender = toPoints font fontSize metrics.Ascender
              Descender = toPoints font fontSize (-metrics.Descender)
              LineHeight = toPoints font fontSize (metrics.Ascender - metrics.Descender + metrics.LineGap)
              SpaceWidth = spaceWidth
              EmWidth = fontSize }

        member _.MeasureWidth text fontName fontSize =
            let font = getFont fontName
            let width = Api.measureWidth font text
            toPoints font fontSize width

/// Module for creating native shapers
module NativeShaper =
    /// Create a shaper from a map of font name to font file path
    let fromFiles (fontPaths: Map<string, string>) : IShaper =
        let fonts =
            fontPaths
            |> Map.map (fun _ path ->
                let data = System.IO.File.ReadAllBytes path
                Api.parseFont data)
        NativeShaper(fonts) :> IShaper

    /// Create a shaper from a map of font name to font data bytes
    let fromBytes (fontData: Map<string, byte[]>) : IShaper =
        let fonts =
            fontData
            |> Map.map (fun _ data -> Api.parseFont data)
        NativeShaper(fonts) :> IShaper

    /// Create a shaper from pre-parsed fonts
    let fromFonts (fonts: Map<string, Api.ParsedFont>) : IShaper =
        NativeShaper(fonts) :> IShaper
