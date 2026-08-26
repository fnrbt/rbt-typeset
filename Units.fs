/// Measurement units and dimension types for typesetting
namespace Rbt.Typeset

open System.IO
open System.IO.Compression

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
    | RgbFlate

/// Source crop rectangle as fractions of the image size.
type ImageCrop = {
    Left: float
    Top: float
    Right: float
    Bottom: float
}

module ImageCrop =
    let none = { Left = 0.0; Top = 0.0; Right = 0.0; Bottom = 0.0 }

    let create left top right bottom = {
        Left = max 0.0 (min 0.999 left)
        Top = max 0.0 (min 0.999 top)
        Right = max 0.0 (min 0.999 right)
        Bottom = max 0.0 (min 0.999 bottom)
    }

    let isEmpty crop =
        crop.Left = 0.0 && crop.Top = 0.0 && crop.Right = 0.0 && crop.Bottom = 0.0

/// Image parsing and utilities
module ImageInfo =
    let private compressRgb (rgb: byte[]) =
        use output = new MemoryStream()
        use zlib = new ZLibStream(output, CompressionLevel.Optimal, true)
        zlib.Write(rgb, 0, rgb.Length)
        zlib.Close()
        output.ToArray()

    let private readLeUInt16 (data: byte[]) offset =
        int data.[offset] ||| (int data.[offset + 1] <<< 8)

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

    let private readGifSubBlocks (data: byte[]) offset =
        let bytes = ResizeArray<byte>()
        let mutable pos = offset
        let mutable doneReading = false
        while not doneReading && pos < data.Length do
            let size = int data.[pos]
            pos <- pos + 1
            if size = 0 then doneReading <- true
            elif pos + size <= data.Length then
                bytes.AddRange(data.[pos .. pos + size - 1])
                pos <- pos + size
            else
                doneReading <- true
        bytes.ToArray(), pos

    let private gifColorTable (data: byte[]) offset count =
        if offset + count * 3 > data.Length then None
        else
            Some [|
                for i in 0 .. count - 1 do
                    let pos = offset + i * 3
                    yield data.[pos], data.[pos + 1], data.[pos + 2]
            |]

    let private decodeGifLzw minCodeSize expectedPixels (data: byte[]) =
        let clearCode = 1 <<< minCodeSize
        let endCode = clearCode + 1

        let resetDictionary () =
            let dict = ResizeArray<byte[]>()
            for i in 0 .. clearCode - 1 do dict.Add([| byte i |])
            dict.Add([||])
            dict.Add([||])
            dict

        let mutable dict = resetDictionary ()
        let mutable codeSize = minCodeSize + 1
        let mutable bitPos = 0
        let mutable previous: byte[] option = None
        let output = ResizeArray<byte>()

        let readCode size =
            if bitPos + size > data.Length * 8 then None
            else
                let mutable value = 0
                for bit in 0 .. size - 1 do
                    let absoluteBit = bitPos + bit
                    let byteValue = int data.[absoluteBit / 8]
                    let bitValue = (byteValue >>> (absoluteBit % 8)) &&& 1
                    value <- value ||| (bitValue <<< bit)
                bitPos <- bitPos + size
                Some value

        let reset () =
            dict <- resetDictionary ()
            codeSize <- minCodeSize + 1
            previous <- None

        let mutable finished = false
        while not finished && output.Count < expectedPixels do
            match readCode codeSize with
            | None -> finished <- true
            | Some code when code = clearCode -> reset ()
            | Some code when code = endCode -> finished <- true
            | Some code ->
                let entry =
                    if code < dict.Count && dict.[code].Length > 0 then Some dict.[code]
                    else
                        previous
                        |> Option.bind (fun prev ->
                            if code = dict.Count then Some (Array.append prev [| prev.[0] |]) else None)
                match entry with
                | None -> finished <- true
                | Some bytes ->
                    output.AddRange(bytes)
                    match previous with
                    | Some prev when dict.Count < 4096 ->
                        dict.Add(Array.append prev [| bytes.[0] |])
                        if dict.Count = (1 <<< codeSize) && codeSize < 12 then codeSize <- codeSize + 1
                    | _ -> ()
                    previous <- Some bytes

        if output.Count < expectedPixels then None
        else Some (output.ToArray().[0 .. expectedPixels - 1])

    let private deinterlaceGif width height (indices: byte[]) =
        let result = Array.zeroCreate indices.Length
        let mutable srcRow = 0
        let copyRows start step =
            let mutable row = start
            while row < height && srcRow < height do
                System.Array.Copy(indices, srcRow * width, result, row * width, width)
                srcRow <- srcRow + 1
                row <- row + step
        copyRows 0 8
        copyRows 4 8
        copyRows 2 4
        copyRows 1 2
        result

    let private fromGif (data: byte[]) : ImageInfo option =
        if data.Length < 13 || not (data.[0..2] = [| byte 'G'; byte 'I'; byte 'F' |]) then None
        else
            let globalPacked = int data.[10]
            let hasGlobalTable = (globalPacked &&& 0x80) <> 0
            let globalTableSize = if hasGlobalTable then 1 <<< ((globalPacked &&& 0x07) + 1) else 0
            let globalTable = if hasGlobalTable then gifColorTable data 13 globalTableSize else None
            let mutable pos = 13 + globalTableSize * 3
            let mutable transparentIndex: int option = None
            let mutable result: ImageInfo option = None

            while result.IsNone && pos < data.Length do
                match data.[pos] with
                | 0x2Cuy when pos + 10 <= data.Length ->
                    let width = readLeUInt16 data (pos + 5)
                    let height = readLeUInt16 data (pos + 7)
                    let packed = int data.[pos + 9]
                    let hasLocalTable = (packed &&& 0x80) <> 0
                    let interlaced = (packed &&& 0x40) <> 0
                    let localTableSize = if hasLocalTable then 1 <<< ((packed &&& 0x07) + 1) else 0
                    let colorTableOffset = pos + 10
                    let colorTable =
                        if hasLocalTable then gifColorTable data colorTableOffset localTableSize
                        else globalTable
                    let imageDataOffset = colorTableOffset + localTableSize * 3
                    if imageDataOffset < data.Length then
                        let minCodeSize = int data.[imageDataOffset]
                        let compressed, _ = readGifSubBlocks data (imageDataOffset + 1)
                        match colorTable, decodeGifLzw minCodeSize (width * height) compressed with
                        | Some table, Some decoded ->
                            let indices = if interlaced then deinterlaceGif width height decoded else decoded
                            let rgb = Array.zeroCreate (width * height * 3)
                            for i in 0 .. width * height - 1 do
                                let index = int indices.[i]
                                let r, g, b = if index < table.Length then table.[index] else (255uy, 255uy, 255uy)
                                let r, g, b = if transparentIndex = Some index then (255uy, 255uy, 255uy) else (r, g, b)
                                rgb.[i * 3] <- r
                                rgb.[i * 3 + 1] <- g
                                rgb.[i * 3 + 2] <- b
                            result <- Some { Data = compressRgb rgb; PixelWidth = width; PixelHeight = height; Format = RgbFlate }
                        | _ -> ()
                    pos <- data.Length
                | 0x21uy when pos + 1 < data.Length ->
                    let label = data.[pos + 1]
                    if label = 0xF9uy && pos + 7 < data.Length && data.[pos + 2] = 4uy then
                        let packed = int data.[pos + 3]
                        transparentIndex <- if (packed &&& 0x01) <> 0 then Some (int data.[pos + 6]) else None
                    let _, next = readGifSubBlocks data (pos + 2)
                    pos <- next
                | 0x3Buy -> pos <- data.Length
                | _ -> pos <- pos + 1
            result

    /// Create ImageInfo from raw bytes, parsing dimensions
    let fromBytes (data: byte[]) : ImageInfo option =
        // Try JPEG first
        match parseJpegDimensions data with
        | Some (w, h) -> Some { Data = data; PixelWidth = w; PixelHeight = h; Format = Jpeg }
        | None ->
            // Try PNG
            match parsePngDimensions data with
            | Some (w, h) -> Some { Data = data; PixelWidth = w; PixelHeight = h; Format = Png }
            | None -> fromGif data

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
