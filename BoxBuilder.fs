/// Helpers for building boxes
namespace Rbt.Typeset.Boxes

open Rbt.Typeset
open Rbt.Typeset.Shaping

/// Box building functions
module Build =
    let hbox (items: HItem list) : Box =
        let width = items |> List.sumBy HItem.width
        let height = items |> List.map HItem.height |> List.fold max 0.0<pt>
        let depth = items |> List.map HItem.depth |> List.fold max 0.0<pt>
        Box.HBox (items, width, height, depth)

    let hboxTo (targetWidth: float<pt>) (items: HItem list) : Box =
        let height = items |> List.map HItem.height |> List.fold max 0.0<pt>
        let depth = items |> List.map HItem.depth |> List.fold max 0.0<pt>
        Box.HBox (items, targetWidth, height, depth)

    let vbox (items: VItem list) : Box =
        let width = items |> List.map VItem.width |> List.fold max 0.0<pt>
        let height = items |> List.sumBy VItem.height
        Box.VBox (items, width, height, 0.0<pt>)

    let textBox (run: ShapedRun) : Box = Box.text run
    let textItem (run: ShapedRun) : HItem = HItemBox (Box.text run)

    let spaceGlue (metrics: FontMetrics) : Glue =
        { Width = metrics.SpaceWidth
          Stretch = metrics.SpaceWidth * 0.5
          Shrink = metrics.SpaceWidth * 0.333
          StretchOrder = 0
          ShrinkOrder = 0 }

/// Text to items conversion
module TextToItems =
    /// Hyphenation function type: word -> list of break positions
    type HyphenationFn = string -> int list

    /// Convert a word to HItems, inserting discretionary hyphens at break points
    let private wordToHItems (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (hyphenate: HyphenationFn option) (word: string) : HItem list =
        match hyphenate with
        | None ->
            // No hyphenation - just the word
            let run = shaper.Shape word fontName fontSize
            [HItemBox (Box.text run)]
        | Some h ->
            let breakPoints = h word
            if breakPoints.IsEmpty then
                // No hyphenation points
                let run = shaper.Shape word fontName fontSize
                [HItemBox (Box.text run)]
            else
                // Split word at hyphenation points and insert discretionary breaks
                let mutable result = []
                let mutable lastPos = 0

                for breakPos in breakPoints do
                    // Add fragment before this break point
                    let fragment = word.Substring(lastPos, breakPos - lastPos)
                    if fragment.Length > 0 then
                        let run = shaper.Shape fragment fontName fontSize
                        result <- HItemBox (Box.text run) :: result

                    // Add discretionary hyphen
                    let hyphenRun = shaper.Shape "-" fontName fontSize
                    let hyphenBox = Some (Box.text hyphenRun)
                    result <- HItemDiscretionary (hyphenBox, None, None) :: result

                    lastPos <- breakPos

                // Add final fragment
                let finalFragment = word.Substring(lastPos)
                if finalFragment.Length > 0 then
                    let run = shaper.Shape finalFragment fontName fontSize
                    result <- HItemBox (Box.text run) :: result

                List.rev result

    let textToHItemsWithHyphenation (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (hyphenate: HyphenationFn option) (text: string) : HItem list =
        let metrics = shaper.GetMetrics fontName fontSize
        let space = Build.spaceGlue metrics
        let words = text.Split([|' '; '\t'|], System.StringSplitOptions.RemoveEmptyEntries)

        if words.Length = 0 then
            // Text is all whitespace - return space glue if non-empty
            if text.Length > 0 then [HItemGlue space]
            else []
        else
            // Check for leading/trailing whitespace
            let startsWithSpace = text.Length > 0 && System.Char.IsWhiteSpace(text.[0])
            let endsWithSpace = text.Length > 0 && System.Char.IsWhiteSpace(text.[text.Length - 1])

            let wordItems =
                words
                |> Array.toList
                |> List.mapi (fun i word ->
                    let wordItems = wordToHItems shaper fontName fontSize hyphenate word
                    if i = 0 then wordItems
                    else [HItemGlue space; HItemPenalty Penalty.zero] @ wordItems)
                |> List.concat

            // Add leading/trailing space glue as needed
            let withLeading = if startsWithSpace then [HItemGlue space] @ wordItems else wordItems
            let withTrailing = if endsWithSpace then withLeading @ [HItemGlue space] else withLeading
            withTrailing

    let textToHItems (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (text: string) : HItem list =
        textToHItemsWithHyphenation shaper fontName fontSize None text

    let paragraphToHItems (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (text: string) : HItem list =
        textToHItems shaper fontName fontSize text

    let paragraphToHItemsWithHyphenation (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (hyphenate: HyphenationFn) (text: string) : HItem list =
        textToHItemsWithHyphenation shaper fontName fontSize (Some hyphenate) text

    let withIndent (indent: float<pt>) (items: HItem list) : HItem list =
        HItemBox (Box.Kern indent) :: items

    let withRaggedRight (items: HItem list) : HItem list =
        items @ [HItemGlue Glue.fil]

    let withCentered (items: HItem list) : HItem list =
        HItemGlue Glue.fil :: items @ [HItemGlue Glue.fil]

    let withRaggedLeft (items: HItem list) : HItem list =
        HItemGlue Glue.fil :: items
