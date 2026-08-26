/// Embedded font resources for Typeset
namespace Rbt.Typeset

open System.Reflection
open Rbt.Pdf

/// Provides access to bundled TrueType fonts
module FontResources =
    let private assembly = Assembly.GetExecutingAssembly()

    let private loadResource name =
        let resourceName = $"Rbt.Typeset.Fonts.{name}"
        use stream = assembly.GetManifestResourceStream(resourceName)
        if isNull stream then
            failwithf "Font resource '%s' not found. Available: %s"
                resourceName
                (assembly.GetManifestResourceNames() |> String.concat ", ")
        let bytes = Array.zeroCreate<byte> (int stream.Length)
        stream.Read(bytes, 0, bytes.Length) |> ignore
        bytes

    /// Load Inter Regular font bytes
    let interRegularBytes () = loadResource "Inter-Regular.ttf"

    /// Load Inter Bold font bytes
    let interBoldBytes () = loadResource "Inter-Bold.ttf"

    /// Load Inter Italic font bytes
    let interItalicBytes () = loadResource "Inter-Italic.ttf"

    /// Load Inter Bold Italic font bytes
    let interBoldItalicBytes () = loadResource "Inter-BoldItalic.ttf"

    /// Load Inter Regular font
    let interRegular () = Font.parseTrueType (interRegularBytes ())

    /// Load Inter Bold font
    let interBold () = Font.parseTrueType (interBoldBytes ())

    /// Load Inter Italic font
    let interItalic () = Font.parseTrueType (interItalicBytes ())

    /// Load Inter Bold Italic font
    let interBoldItalic () = Font.parseTrueType (interBoldItalicBytes ())

    /// Get all Inter fonts as a map suitable for FsPdfShaper
    let interFonts () : Map<string, Font.TrueTypeFont> =
        Map.ofList [
            "Inter", interRegular ()
            "Inter-Bold", interBold ()
            "Inter-Italic", interItalic ()
            "Inter-BoldItalic", interBoldItalic ()
        ]

    /// Create a shaper with Inter fonts
    let interShaper () : Shaping.IShaper =
        Shaping.FsPdfShaper(interFonts ()) :> Shaping.IShaper
