/// Measurement units and dimension types for typesetting
namespace Typeset

/// Points - 1/72 inch, the standard PDF unit
[<Measure>] type pt

/// Font units - design units (typically 1000 or 2048 per em)
[<Measure>] type fu

/// Dimensionless ratio (for percentages, etc.)
[<Measure>] type ratio

/// A dimension that can be computed lazily based on context
type Dim =
    /// Fixed dimension in points
    | Fixed of float<pt>
    /// Percentage of container width/height
    | Percent of float<ratio>
    /// Fill remaining space (like CSS flex: 1)
    | Fill
    /// Fit to content size
    | Content

/// Utility functions for dimensions
module Dim =
    /// Convert a fixed point value
    let pts (v: float) : Dim = Fixed (v * 1.0<pt>)

    /// Convert a percentage (0-100)
    let pct (v: float) : Dim = Percent (v / 100.0 * 1.0<ratio>)

    /// Resolve a dimension given container size and content size
    let resolve (containerSize: float<pt>) (contentSize: float<pt>) (dim: Dim) : float<pt> =
        match dim with
        | Fixed v -> v
        | Percent r -> containerSize * (float r)
        | Fill -> containerSize
        | Content -> contentSize

/// Common point values
module Points =
    let zero = 0.0<pt>
    let inch = 72.0<pt>
    let cm = 28.3465<pt>
    let mm = 2.83465<pt>

    /// Convert inches to points
    let fromInches (inches: float) = inches * inch

    /// Convert centimeters to points
    let fromCm (centimeters: float) = centimeters * cm

    /// Convert millimeters to points
    let fromMm (millimeters: float) = millimeters * mm

/// Font unit conversions
module FontUnits =
    /// Convert font units to points given units per em and font size
    let toPoints (unitsPerEm: int) (fontSize: float<pt>) (fontUnits: int) : float<pt> =
        float fontUnits / float unitsPerEm * fontSize

    /// Convert font units to points (float version)
    let toPointsF (unitsPerEm: int) (fontSize: float<pt>) (fontUnits: float) : float<pt> =
        fontUnits / float unitsPerEm * fontSize

/// RGBA color (0.0-1.0 range)
type Color = {
    R: float
    G: float
    B: float
    /// Alpha (opacity): 0.0 = transparent, 1.0 = opaque
    A: float
}

/// Common colors
module Colors =
    let black = { R = 0.0; G = 0.0; B = 0.0; A = 1.0 }
    let white = { R = 1.0; G = 1.0; B = 1.0; A = 1.0 }
    let red = { R = 1.0; G = 0.0; B = 0.0; A = 1.0 }
    let green = { R = 0.0; G = 1.0; B = 0.0; A = 1.0 }
    let blue = { R = 0.0; G = 0.0; B = 1.0; A = 1.0 }
    let transparent = { R = 0.0; G = 0.0; B = 0.0; A = 0.0 }
    let gray level = { R = level; G = level; B = level; A = 1.0 }

    let rgb r g b = { R = r; G = g; B = b; A = 1.0 }
    let rgba r g b a = { R = r; G = g; B = b; A = a }
    let hex (h: int) =
        { R = float ((h >>> 16) &&& 0xFF) / 255.0
          G = float ((h >>> 8) &&& 0xFF) / 255.0
          B = float (h &&& 0xFF) / 255.0
          A = 1.0 }
    let hexa (h: int) (a: float) =
        { R = float ((h >>> 16) &&& 0xFF) / 255.0
          G = float ((h >>> 8) &&& 0xFF) / 255.0
          B = float (h &&& 0xFF) / 255.0
          A = a }

    /// Set opacity of an existing color
    let withAlpha (a: float) (color: Color) = { color with A = a }

/// Border style
type BorderStyle = {
    /// Border color
    Color: Color
    /// Border width
    Width: float<pt>
}

/// Image information with intrinsic dimensions
type ImageInfo = {
    /// Raw image data (PNG or JPEG)
    Data: byte[]
    /// Image width in pixels
    PixelWidth: int
    /// Image height in pixels
    PixelHeight: int
    /// Image format
    Format: ImageFormat
}

and ImageFormat =
    | Jpeg
    | Png

/// Image parsing and utilities
module ImageInfo =
    /// Parse JPEG dimensions from header
    let private parseJpegDimensions (data: byte[]) : (int * int) option =
        if data.Length < 2 || data.[0] <> 0xFFuy || data.[1] <> 0xD8uy then
            None  // Not a JPEG
        else
            let mutable i = 2
            let mutable result : (int * int) option = None
            while i < data.Length - 8 && result.IsNone do
                if data.[i] <> 0xFFuy then
                    i <- i + 1
                else
                    let marker = data.[i + 1]
                    // SOF0-SOF3, SOF5-SOF7, SOF9-SOF11, SOF13-SOF15 contain dimensions
                    if (marker >= 0xC0uy && marker <= 0xC3uy) ||
                       (marker >= 0xC5uy && marker <= 0xC7uy) ||
                       (marker >= 0xC9uy && marker <= 0xCBuy) ||
                       (marker >= 0xCDuy && marker <= 0xCFuy) then
                        // Height at offset 5, width at offset 7 (big-endian)
                        let height = (int data.[i + 5] <<< 8) ||| int data.[i + 6]
                        let width = (int data.[i + 7] <<< 8) ||| int data.[i + 8]
                        result <- Some (width, height)
                    elif marker = 0xD9uy then  // EOI
                        i <- data.Length  // Exit loop
                    elif marker = 0x01uy || (marker >= 0xD0uy && marker <= 0xD8uy) then
                        // Standalone markers, no length
                        i <- i + 2
                    else
                        // Skip segment
                        if i + 3 < data.Length then
                            let segLen = (int data.[i + 2] <<< 8) ||| int data.[i + 3]
                            i <- i + 2 + segLen
                        else
                            i <- data.Length
            result

    /// Parse PNG dimensions from header
    let private parsePngDimensions (data: byte[]) : (int * int) option =
        // PNG signature: 89 50 4E 47 0D 0A 1A 0A
        if data.Length < 24 then None
        elif data.[0] <> 0x89uy || data.[1] <> 0x50uy || data.[2] <> 0x4Euy || data.[3] <> 0x47uy then
            None  // Not a PNG
        else
            // IHDR chunk starts at byte 8, width at 16, height at 20 (big-endian)
            let width = (int data.[16] <<< 24) ||| (int data.[17] <<< 16) ||| (int data.[18] <<< 8) ||| int data.[19]
            let height = (int data.[20] <<< 24) ||| (int data.[21] <<< 16) ||| (int data.[22] <<< 8) ||| int data.[23]
            Some (width, height)

    /// Create ImageInfo from raw bytes, parsing dimensions
    let fromBytes (data: byte[]) : ImageInfo option =
        // Try JPEG first
        match parseJpegDimensions data with
        | Some (w, h) -> Some { Data = data; PixelWidth = w; PixelHeight = h; Format = Jpeg }
        | None ->
            // Try PNG
            match parsePngDimensions data with
            | Some (w, h) -> Some { Data = data; PixelWidth = w; PixelHeight = h; Format = Png }
            | None -> None

    /// Get aspect ratio (width / height)
    let aspectRatio (img: ImageInfo) : float =
        float img.PixelWidth / float img.PixelHeight

    /// Calculate display size to fit within max dimensions, preserving aspect ratio
    let fitWithin (maxWidth: float<pt>) (maxHeight: float<pt>) (img: ImageInfo) : float<pt> * float<pt> =
        let aspect = aspectRatio img
        let widthFromHeight = maxHeight * aspect
        let heightFromWidth = maxWidth / aspect

        if widthFromHeight <= maxWidth then
            // Height is the constraint
            (widthFromHeight, maxHeight)
        else
            // Width is the constraint
            (maxWidth, heightFromWidth)

    /// Calculate display size with fixed width, preserving aspect ratio
    let withWidth (width: float<pt>) (img: ImageInfo) : float<pt> * float<pt> =
        let aspect = aspectRatio img
        (width, width / aspect)

    /// Calculate display size with fixed height, preserving aspect ratio
    let withHeight (height: float<pt>) (img: ImageInfo) : float<pt> * float<pt> =
        let aspect = aspectRatio img
        (height * aspect, height)
