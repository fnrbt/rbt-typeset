/// Main API for the typesetting library
namespace Rbt.Typeset

open Rbt.Typeset.Shaping
open Rbt.Typeset.Boxes
open Rbt.Typeset.Breaking
open Rbt.Typeset.Pages
open Rbt.Typeset.Styles
open Rbt.Typeset.Document
open Rbt.Typeset.Render
open Rbt.Typeset.Hyphenation
open Rbt.Pdf

/// Main typesetting API
module Typeset =

    /// Internal shaper backend selection (do not change unless debugging)
    [<RequireQualifiedAccess>]
    type internal ShaperBackend =
        | FsPdf
        | Native

    /// Configuration for the typesetter
    type Config = {
        /// Fonts to load (name -> file path or bytes)
        Fonts: Map<string, FontSource>
        /// Images to include (name -> image info with dimensions)
        Images: Map<string, ImageInfo>
        /// Default stylesheet
        Stylesheet: StyleSheet
        /// Default page template
        PageTemplate: PageTemplate
        /// Enable hyphenation
        Hyphenation: bool
        /// Enable hanging punctuation
        HangingPunctuation: bool
    }
    and FontSource =
        | FontPath of string
        | FontBytes of byte[]

    /// Default configuration
    let defaultConfig = {
        Fonts = Map.empty
        Images = Map.empty
        Stylesheet = DefaultStyles.defaults
        PageTemplate = PageTemplate.defaults
        Hyphenation = false
        HangingPunctuation = false
    }

    // Internal: which shaper backend to use (Native is the only supported option)
    let private shaperBackend = ShaperBackend.Native

    /// Load fonts for FsPdf shaper
    let private loadFontsFsPdf (config: Config) : Map<string, Font.TrueTypeFont> =
        config.Fonts
        |> Map.map (fun _ source ->
            match source with
            | FontPath path -> Font.loadTrueType path
            | FontBytes bytes -> Font.parseTrueType bytes)

    /// Load fonts for native shaper
    let private loadFontsNative (config: Config) : Map<string, global.Rbt.Shaper.Shaper.ParsedFont> =
        config.Fonts
        |> Map.map (fun _ source ->
            match source with
            | FontPath path ->
                let data = System.IO.File.ReadAllBytes path
                global.Rbt.Shaper.Shaper.parseFont data
            | FontBytes bytes ->
                global.Rbt.Shaper.Shaper.parseFont bytes)

    /// Create a shaper from configuration
    let private createShaper (config: Config) : IShaper * Map<string, Font.TrueTypeFont> =
        match shaperBackend with
        | ShaperBackend.FsPdf ->
            let fonts = loadFontsFsPdf config
            (Shaper.fromFonts fonts, fonts)
        | ShaperBackend.Native ->
            let nativeFonts = loadFontsNative config
            let fsPdfFonts = loadFontsFsPdf config  // Still need FsPdf fonts for PDF generation
            (NativeShaper.fromFonts nativeFonts, fsPdfFonts)

    /// Render a document to PDF bytes
    let render (config: Config) (doc: Document) : byte[] =
        let (shaper, fonts) = createShaper config

        // Apply defaults from config if not set in document
        let doc = {
            doc with
                Stylesheet = doc.Stylesheet
                PageTemplate = doc.PageTemplate
        }

        // Set up hyphenation if enabled
        let hyphenate =
            if config.Hyphenation then
                let hyphenator = Hyphenator.english ()
                Some hyphenator.Hyphenate
            else
                None

        // Set up hanging punctuation if enabled
        let hangingPunct =
            if config.HangingPunctuation then
                Breaking.BuildLines.HangingPunctuationConfig.defaults
            else
                Breaking.BuildLines.HangingPunctuationConfig.disabled

        PdfBuilder.buildFromDocumentWithOptionsAndImages shaper hyphenate hangingPunct doc fonts config.Images

    /// Render elements to PDF bytes using defaults
    let renderElements (config: Config) (elements: Element list) : byte[] =
        let doc = {
            Document.empty with
                Elements = elements
                Stylesheet = config.Stylesheet
                PageTemplate = config.PageTemplate
        }
        render config doc

    /// Quick render with minimal configuration
    let quickRender (fontPath: string) (elements: Element list) : byte[] =
        let config = {
            defaultConfig with
                Fonts = Map.ofList ["Helvetica", FontPath fontPath]
        }
        renderElements config elements

/// Convenience module for building and rendering documents
module TypesetDocument =

    /// Create a document builder with configuration
    type TypesetBuilder(config: Typeset.Config) =
        let mutable doc = Document.empty

        member _.Title(title) = doc <- { doc with Title = Some title }; doc
        member _.Author(author) = doc <- { doc with Author = Some author }; doc
        member _.Elements(elements) = doc <- { doc with Elements = elements }; doc

        member _.Render() = Typeset.render config doc

        member _.ToBytes() = Typeset.render config doc

    /// Create a new typeset builder
    let create config = TypesetBuilder(config)

    /// Render a document to PDF
    let toPdfBytes (config: Typeset.Config) (doc: Document) : byte[] =
        Typeset.render config doc

    /// Save a document to a file
    let saveToFile (path: string) (config: Typeset.Config) (doc: Document) : unit =
        let bytes = toPdfBytes config doc
        System.IO.File.WriteAllBytes(path, bytes)

/// Re-export main types for convenient access
[<AutoOpen>]
module TypesetTypes =
    // Document
    type Document = Document.Document
    type Element = Document.Element

    // Styles
    type StyleSheet = Styles.StyleSheet
    type TextStyle = Styles.TextStyle
    type ParagraphStyle = Styles.ParagraphStyle

    // Pages
    type PageTemplate = Pages.PageTemplate
    type PageGeometry = Pages.PageGeometry

    // Colors
    type Color = Styles.Color

/// Example usage and documentation
module Examples =
    open DocumentBuilder

    /// Example: Simple document
    let simpleDocument () =
        document {
            h1 "Hello, World!"
            paragraph "This is a simple document created with Rbt.Typeset."
            paragraph "It demonstrates the basic typesetting capabilities."
        }

    /// Example: Document with lists
    let documentWithLists () =
        document {
            h1 "Shopping List"
            bullets [
                "Apples"
                "Bananas"
                "Oranges"
            ]

            h2 "Recipe Steps"
            numbered [
                "Preheat oven to 350F"
                "Mix ingredients"
                "Bake for 30 minutes"
            ]
        }

    /// Example: Multi-page document
    let multiPageDocument () =
        document {
            h1 "Chapter 1"
            paragraph "This is the first chapter with lots of text..."

            pageBreak

            h1 "Chapter 2"
            paragraph "This is the second chapter..."
        }

    /// Example: Custom styling
    let customStyledDocument () =
        let customBody = {
            DefaultStyles.body with
                Text = { DefaultStyles.bodyText with FontSize = 12.0<pt> }
                Alignment = Justified
                FirstLineIndent = 24.0<pt>
        }

        document {
            styledParagraph "This paragraph uses custom styling." customBody
        }
