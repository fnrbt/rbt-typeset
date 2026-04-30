namespace Typeset.Wire

open System
open System.Text

module FontRefs =
    type ServerFont = {
        Reference: string
        Family: string
        Weight: int
        Style: string
        DisplayName: string
        ContentType: string
        Data: byte[]
    }

    let private bytes (value: string) = Encoding.UTF8.GetBytes(value)
    let referenceBytes (reference: string) = bytes reference
    let referenceString (data: byte[]) = Encoding.UTF8.GetString(data)

    let private font reference family weight style displayName data = {
        Reference = reference
        Family = family
        Weight = weight
        Style = style
        DisplayName = displayName
        ContentType = "font/ttf"
        Data = data
    }

    let builtinFonts =
        [
            font "builtin:inter-regular" "Inter" 400 "normal" "Inter Regular" (global.Typeset.FontResources.interRegularBytes ())
            font "builtin:inter-bold" "Inter" 700 "normal" "Inter Bold" (global.Typeset.FontResources.interBoldBytes ())
            font "builtin:inter-italic" "Inter" 400 "italic" "Inter Italic" (global.Typeset.FontResources.interItalicBytes ())
            font "builtin:inter-bolditalic" "Inter" 700 "italic" "Inter Bold Italic" (global.Typeset.FontResources.interBoldItalicBytes ())
        ]
        |> List.map (fun face -> face.Reference, face)
        |> Map.ofList

    let tryBuiltin reference = builtinFonts |> Map.tryFind reference

    let private builtinReferenceForFace = function
        | "Inter" | "Helvetica" -> Some "builtin:inter-regular"
        | "Inter-Bold" | "Helvetica-Bold" -> Some "builtin:inter-bold"
        | "Inter-Italic" | "Inter-Oblique" | "Helvetica-Italic" | "Helvetica-Oblique" -> Some "builtin:inter-italic"
        | "Inter-BoldItalic" | "Inter-BoldOblique" | "Helvetica-BoldItalic" | "Helvetica-BoldOblique" -> Some "builtin:inter-bolditalic"
        | _ -> None

    let assetForFace face =
        builtinReferenceForFace face
        |> Option.map (fun reference -> { Id = face; Kind = FontRef; Data = referenceBytes reference })

    let builtinConfig () : global.Typeset.Typeset.Config =
        { global.Typeset.Typeset.defaultConfig with
            Fonts =
                Map.ofList [
                    "Inter", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interRegularBytes ())
                    "Inter-Bold", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interBoldBytes ())
                    "Inter-Italic", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interItalicBytes ())
                    "Inter-BoldItalic", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interBoldItalicBytes ())
                    "Helvetica", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interRegularBytes ())
                    "Helvetica-Bold", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interBoldBytes ())
                    "Helvetica-Italic", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interItalicBytes ())
                    "Helvetica-BoldItalic", global.Typeset.Typeset.FontBytes (global.Typeset.FontResources.interBoldItalicBytes ())
                ] }

    let resolveFontRefs (resolver: string -> ServerFont option) (config: global.Typeset.Typeset.Config) (doc: Document) =
        doc.Assets
        |> List.fold (fun (current: global.Typeset.Typeset.Config) asset ->
            match asset.Kind with
            | FontRef ->
                let reference = referenceString asset.Data
                match resolver reference with
                | Some font -> { current with Fonts = current.Fonts.Add(asset.Id, global.Typeset.Typeset.FontBytes font.Data) }
                | None -> invalidOp (sprintf "Unknown Typeset font reference '%s'" reference)
            | _ -> current) config

    let resolveBuiltinFontRefs config doc = resolveFontRefs tryBuiltin config doc

    let cssFamilyName (reference: string) = "rb-font-" + reference.Replace(":", "-").Replace("/", "-")

    let builtinCss urlForReference =
        builtinFonts
        |> Map.toList
        |> List.map (fun (reference, face) ->
            sprintf "@font-face { font-family: '%s'; src: url('%s') format('truetype'); font-weight: %d; font-style: %s; font-display: swap; }" (cssFamilyName reference) (urlForReference reference) face.Weight face.Style)
        |> String.concat "\n"
