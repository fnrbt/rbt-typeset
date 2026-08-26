namespace Rbt.Typeset.Wire

open System
open System.Text

module internal FontRefs =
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
            font "builtin:inter-regular" "Inter" 400 "normal" "Inter Regular" (global.Rbt.Typeset.FontResources.interRegularBytes ())
            font "builtin:inter-bold" "Inter" 700 "normal" "Inter Bold" (global.Rbt.Typeset.FontResources.interBoldBytes ())
            font "builtin:inter-italic" "Inter" 400 "italic" "Inter Italic" (global.Rbt.Typeset.FontResources.interItalicBytes ())
            font "builtin:inter-bolditalic" "Inter" 700 "italic" "Inter Bold Italic" (global.Rbt.Typeset.FontResources.interBoldItalicBytes ())
        ]
        |> List.map (fun face -> face.Reference, face)
        |> Map.ofList

    let tryBuiltin reference = builtinFonts |> Map.tryFind reference

    let private wordSansFamilies =
        Set.ofList [
            "aptos"; "aptos display"; "aptos body"; "arial"; "arialmt"; "calibri"; "calibri light"; "helvetica"; "inter"; "segoe ui"
            "cambria"; "georgia"; "times"; "times new roman"
            "consolas"; "courier"; "courier new"
        ]

    let private stripSuffix suffix (value: string) =
        if value.EndsWith(suffix, StringComparison.OrdinalIgnoreCase) then Some (value.Substring(0, value.Length - suffix.Length)) else None

    let private splitFace (face: string) =
        match stripSuffix "-BoldItalic" face |> Option.orElseWith (fun () -> stripSuffix "-BoldOblique" face) with
        | Some family -> family, "builtin:inter-bolditalic"
        | None ->
            match stripSuffix "-Italic" face |> Option.orElseWith (fun () -> stripSuffix "-Oblique" face) with
            | Some family -> family, "builtin:inter-italic"
            | None ->
                match stripSuffix "-Bold" face with
                | Some family -> family, "builtin:inter-bold"
                | None -> face, "builtin:inter-regular"

    let referenceForFace face =
        let family, reference = splitFace face
        if wordSansFamilies.Contains(family.Trim().ToLowerInvariant()) then Some reference else None

    let assetForFace face =
        referenceForFace face
        |> Option.map (fun reference -> { Id = face; Kind = FontRef; Data = referenceBytes reference })

    let private configuredFaces =
        [
            "Aptos"; "Aptos Display"; "Aptos Body"; "Arial"; "ArialMT"; "Calibri"; "Calibri Light"; "Cambria"; "Consolas"; "Courier"; "Courier New"; "Georgia"; "Helvetica"; "Inter"; "Segoe UI"; "Times"; "Times New Roman"
        ]

    let private faceVariants family =
        [
            family, "builtin:inter-regular"
            family + "-Bold", "builtin:inter-bold"
            family + "-Italic", "builtin:inter-italic"
            family + "-BoldItalic", "builtin:inter-bolditalic"
        ]

    let builtinConfig () : global.Rbt.Typeset.Typeset.Config =
        { global.Rbt.Typeset.Typeset.defaultConfig with
            Fonts =
                configuredFaces
                |> List.collect faceVariants
                |> List.choose (fun (face, reference) -> tryBuiltin reference |> Option.map (fun font -> face, global.Rbt.Typeset.Typeset.FontBytes font.Data))
                |> Map.ofList }

    let resolveFontRefs (resolver: string -> ServerFont option) (config: global.Rbt.Typeset.Typeset.Config) (doc: Document) =
        doc.Assets
        |> List.fold (fun (current: global.Rbt.Typeset.Typeset.Config) asset ->
            match asset.Kind with
            | FontRef ->
                let reference = referenceString asset.Data
                match resolver reference with
                | Some font -> { current with Fonts = current.Fonts.Add(asset.Id, global.Rbt.Typeset.Typeset.FontBytes font.Data) }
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
