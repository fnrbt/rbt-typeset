/// Line breaking algorithm
namespace Rbt.Typeset.Breaking

open Rbt.Typeset
open Rbt.Typeset.Boxes

/// Text alignment
type Alignment =
    | Justified
    | RaggedRight
    | RaggedLeft
    | Centered

/// Hyphenation interface
type IHyphenator =
    abstract Hyphenate: word:string -> int list

type NoHyphenation() =
    interface IHyphenator with
        member _.Hyphenate _ = []

/// Tracking configuration for letter-spacing adjustments
type TrackingConfig = {
    /// Enable tracking adjustments
    Enabled: bool
    /// Maximum stretch per character (fraction of em, e.g., 0.02 = 2%)
    MaxStretch: float
    /// Maximum shrink per character (fraction of em, e.g., 0.01 = 1%)
    MaxShrink: float
}

module TrackingConfig =
    let disabled = { Enabled = false; MaxStretch = 0.0; MaxShrink = 0.0 }
    let defaults = { Enabled = true; MaxStretch = 0.02; MaxShrink = 0.01 }

/// Font expansion configuration (hz-program style horizontal glyph scaling)
type FontExpansionConfig = {
    /// Enable font expansion
    Enabled: bool
    /// Maximum stretch (e.g., 0.02 = +2% horizontal scale)
    MaxStretch: float
    /// Maximum shrink (e.g., 0.02 = -2% horizontal scale)
    MaxShrink: float
}

module FontExpansionConfig =
    let disabled = { Enabled = false; MaxStretch = 0.0; MaxShrink = 0.0 }
    let defaults = { Enabled = true; MaxStretch = 0.02; MaxShrink = 0.02 }

/// Line break parameters
type LineBreakParams = {
    LineWidth: float<pt>
    Tolerance: float
    Alignment: Alignment
    Hyphenator: IHyphenator
    /// Tracking configuration for letter-spacing adjustments
    Tracking: TrackingConfig
    /// Font expansion configuration for horizontal glyph scaling
    FontExpansion: FontExpansionConfig
}

module LineBreakParams =
    let defaults = {
        LineWidth = 468.0<pt>
        Tolerance = 1.0
        Alignment = Justified
        Hyphenator = NoHyphenation()
        Tracking = TrackingConfig.disabled
        FontExpansion = FontExpansionConfig.disabled
    }

    let withWidth width p = { p with LineWidth = width }
    let withAlignment align p = { p with Alignment = align }
    let withTracking config p = { p with Tracking = config }
    let withFontExpansion config p = { p with FontExpansion = config }

/// Break result
type BreakResult = {
    Lines: HItem list list
    TotalDemerits: float
    Ratios: float list
    /// Per-line tracking adjustments (extra space per glyph)
    TrackingAdjustments: float<pt> list
    /// Per-line glyph scale factors for font expansion (1.0 = no scaling)
    GlyphScales: float list
}

/// Simple greedy line breaking
module KnuthPlass =
    let private isGlue = function
        | HItemGlue _ -> true
        | _ -> false

    /// Count glyphs in a line (for tracking calculations)
    let private countGlyphs (items: HItem list) : int =
        items |> List.sumBy (function
            | HItemBox (Box.Content (Text run, _, _, _)) -> run.Glyphs.Length
            | HItemBox (Box.Content (StyledText (run, _), _, _, _)) -> run.Glyphs.Length
            | _ -> 0)

    /// Calculate the adjustment ratio for a line to fit target width
    let private calculateRatio (targetWidth: float<pt>) (items: HItem list) : float =
        let naturalWidth = items |> List.sumBy HItem.width

        let totalStretch =
            items |> List.sumBy (function
                | HItemGlue g when g.StretchOrder = 0 -> g.Stretch
                | _ -> 0.0<pt>)

        let totalShrink =
            items |> List.sumBy (function
                | HItemGlue g when g.ShrinkOrder = 0 -> g.Shrink
                | _ -> 0.0<pt>)

        let diff = targetWidth - naturalWidth
        if diff > 0.0<pt> then
            // Need to stretch
            if totalStretch > 0.0<pt> then float diff / float totalStretch
            else 0.0
        elif diff < 0.0<pt> then
            // Need to shrink
            if totalShrink > 0.0<pt> then float diff / float totalShrink
            else 0.0
        else 0.0

    /// Calculate adjustment ratio and tracking adjustment
    /// Returns (ratio, trackingPerGlyph) where tracking is the extra space per glyph in points
    let private calculateRatioWithTracking (targetWidth: float<pt>) (tracking: TrackingConfig) (items: HItem list) : float * float<pt> =
        let naturalWidth = items |> List.sumBy HItem.width
        let diff = targetWidth - naturalWidth

        // Glue stretch/shrink
        let totalStretch =
            items |> List.sumBy (function
                | HItemGlue g when g.StretchOrder = 0 -> g.Stretch
                | _ -> 0.0<pt>)

        let totalShrink =
            items |> List.sumBy (function
                | HItemGlue g when g.ShrinkOrder = 0 -> g.Shrink
                | _ -> 0.0<pt>)

        if not tracking.Enabled then
            // No tracking - use glue only
            let ratio =
                if diff > 0.0<pt> then
                    if totalStretch > 0.0<pt> then float diff / float totalStretch else 0.0
                elif diff < 0.0<pt> then
                    if totalShrink > 0.0<pt> then float diff / float totalShrink else 0.0
                else 0.0
            (ratio, 0.0<pt>)
        else
            // Calculate tracking capacity
            let glyphCount = countGlyphs items
            if glyphCount <= 1 then
                // Not enough glyphs for tracking - use glue only
                let ratio =
                    if diff > 0.0<pt> then
                        if totalStretch > 0.0<pt> then float diff / float totalStretch else 0.0
                    elif diff < 0.0<pt> then
                        if totalShrink > 0.0<pt> then float diff / float totalShrink else 0.0
                    else 0.0
                (ratio, 0.0<pt>)
            else
                // Estimate average font size from first text box
                let avgFontSize =
                    items |> List.tryPick (function
                        | HItemBox (Box.Content (Text run, _, _, _)) -> Some run.FontSize
                        | HItemBox (Box.Content (StyledText (run, _), _, _, _)) -> Some run.FontSize
                        | _ -> None)
                    |> Option.defaultValue 12.0<pt>

                // Tracking capacity (glyphCount - 1 gaps between glyphs)
                let trackingGaps = float (glyphCount - 1)
                let maxTrackingStretch = trackingGaps * tracking.MaxStretch * avgFontSize
                let maxTrackingShrink = trackingGaps * tracking.MaxShrink * avgFontSize

                if diff > 0.0<pt> then
                    // Need to stretch
                    let diffVal = float diff
                    let stretchVal = float totalStretch
                    let trackingStretchVal = float maxTrackingStretch

                    if stretchVal >= diffVal then
                        // Glue can handle it alone
                        (diffVal / stretchVal, 0.0<pt>)
                    elif stretchVal + trackingStretchVal >= diffVal then
                        // Combine glue + tracking
                        // Use all glue stretch, remainder goes to tracking
                        let glueUsed = stretchVal
                        let trackingNeeded = diffVal - glueUsed
                        let trackingPerGap = trackingNeeded / trackingGaps
                        (1.0, trackingPerGap * 1.0<pt>)
                    else
                        // Max out both (ratio > 1.0 indicates overfull)
                        let totalAvailable = stretchVal + trackingStretchVal
                        if totalAvailable > 0.0 then
                            let ratio = diffVal / stretchVal
                            (ratio, maxTrackingStretch / trackingGaps)
                        else
                            (0.0, 0.0<pt>)
                elif diff < 0.0<pt> then
                    // Need to shrink (diff is negative)
                    let diffVal = abs (float diff)
                    let shrinkVal = float totalShrink
                    let trackingShrinkVal = float maxTrackingShrink

                    if shrinkVal >= diffVal then
                        // Glue can handle it alone
                        (-(diffVal / shrinkVal), 0.0<pt>)
                    elif shrinkVal + trackingShrinkVal >= diffVal then
                        // Combine glue + tracking
                        let glueUsed = shrinkVal
                        let trackingNeeded = diffVal - glueUsed
                        let trackingPerGap = -trackingNeeded / trackingGaps
                        (-1.0, trackingPerGap * 1.0<pt>)
                    else
                        // Max out both
                        let totalAvailable = shrinkVal + trackingShrinkVal
                        if totalAvailable > 0.0 then
                            let ratio = -(diffVal / shrinkVal)
                            (ratio, -maxTrackingShrink / trackingGaps)
                        else
                            (0.0, 0.0<pt>)
                else
                    (0.0, 0.0<pt>)

    /// Calculate text width (sum of all glyph advances)
    let private calculateTextWidth (items: HItem list) : float<pt> =
        items |> List.sumBy (function
            | HItemBox (Box.Content (Text run, _, _, _)) -> run.TotalAdvance
            | HItemBox (Box.Content (StyledText (run, _), _, _, _)) -> run.TotalAdvance
            | _ -> 0.0<pt>)

    /// Calculate adjustment ratio, tracking, and font expansion scale
    /// Returns (ratio, trackingPerGlyph, glyphScale) where glyphScale is the horizontal scaling factor
    let private calculateRatioWithExpansion
        (targetWidth: float<pt>)
        (tracking: TrackingConfig)
        (expansion: FontExpansionConfig)
        (items: HItem list)
        : float * float<pt> * float =

        let naturalWidth = items |> List.sumBy HItem.width
        let diff = targetWidth - naturalWidth

        // Glue stretch/shrink
        let totalStretch =
            items |> List.sumBy (function
                | HItemGlue g when g.StretchOrder = 0 -> g.Stretch
                | _ -> 0.0<pt>)

        let totalShrink =
            items |> List.sumBy (function
                | HItemGlue g when g.ShrinkOrder = 0 -> g.Shrink
                | _ -> 0.0<pt>)

        let glyphCount = countGlyphs items
        let textWidth = calculateTextWidth items

        // Calculate tracking and expansion capacities
        let avgFontSize =
            items |> List.tryPick (function
                | HItemBox (Box.Content (Text run, _, _, _)) -> Some run.FontSize
                | HItemBox (Box.Content (StyledText (run, _), _, _, _)) -> Some run.FontSize
                | _ -> None)
            |> Option.defaultValue 12.0<pt>

        let trackingGaps = float (max 0 (glyphCount - 1))
        let maxTrackingStretch = if tracking.Enabled then trackingGaps * tracking.MaxStretch * avgFontSize else 0.0<pt>
        let maxTrackingShrink = if tracking.Enabled then trackingGaps * tracking.MaxShrink * avgFontSize else 0.0<pt>

        let maxExpansionStretch = if expansion.Enabled then textWidth * expansion.MaxStretch else 0.0<pt>
        let maxExpansionShrink = if expansion.Enabled then textWidth * expansion.MaxShrink else 0.0<pt>

        if diff > 0.0<pt> then
            // Need to stretch
            let diffVal = float diff
            let stretchVal = float totalStretch
            let trackingVal = float maxTrackingStretch
            let expansionVal = float maxExpansionStretch

            // Priority order: glue first, then expansion, then tracking
            if stretchVal >= diffVal then
                // Glue handles it
                (diffVal / stretchVal, 0.0<pt>, 1.0)
            elif stretchVal + expansionVal >= diffVal then
                // Glue + expansion
                let remaining = diffVal - stretchVal
                let expansionFraction = remaining / expansionVal
                let scale = 1.0 + expansion.MaxStretch * expansionFraction
                (1.0, 0.0<pt>, scale)
            elif stretchVal + expansionVal + trackingVal >= diffVal then
                // Glue + expansion + tracking
                let remaining = diffVal - stretchVal - expansionVal
                let trackingPerGap = if trackingGaps > 0.0 then remaining / trackingGaps else 0.0
                (1.0, trackingPerGap * 1.0<pt>, 1.0 + expansion.MaxStretch)
            else
                // Max everything out
                let scale = 1.0 + expansion.MaxStretch
                let trackingPerGap = if trackingGaps > 0.0 then float maxTrackingStretch / trackingGaps else 0.0
                let ratio = if stretchVal > 0.0 then diffVal / stretchVal else 0.0
                (ratio, trackingPerGap * 1.0<pt>, scale)

        elif diff < 0.0<pt> then
            // Need to shrink
            let diffVal = abs (float diff)
            let shrinkVal = float totalShrink
            let trackingVal = float maxTrackingShrink
            let expansionVal = float maxExpansionShrink

            if shrinkVal >= diffVal then
                // Glue handles it
                (-(diffVal / shrinkVal), 0.0<pt>, 1.0)
            elif shrinkVal + expansionVal >= diffVal then
                // Glue + expansion
                let remaining = diffVal - shrinkVal
                let expansionFraction = remaining / expansionVal
                let scale = 1.0 - expansion.MaxShrink * expansionFraction
                (-1.0, 0.0<pt>, scale)
            elif shrinkVal + expansionVal + trackingVal >= diffVal then
                // Glue + expansion + tracking
                let remaining = diffVal - shrinkVal - expansionVal
                let trackingPerGap = if trackingGaps > 0.0 then -remaining / trackingGaps else 0.0
                (-1.0, trackingPerGap * 1.0<pt>, 1.0 - expansion.MaxShrink)
            else
                // Max everything out
                let scale = 1.0 - expansion.MaxShrink
                let trackingPerGap = if trackingGaps > 0.0 then -(float maxTrackingShrink) / trackingGaps else 0.0
                let ratio = if shrinkVal > 0.0 then -(diffVal / shrinkVal) else 0.0
                (ratio, trackingPerGap * 1.0<pt>, scale)
        else
            (0.0, 0.0<pt>, 1.0)

    /// A break opportunity with accumulated state
    type private BreakOpp = {
        Index: int                          // Index in source items
        ItemsBefore: HItem list             // Items to include in line (reversed)
        WidthBefore: float<pt>              // Width of items before break
        PreBreak: Box option                // Box to append if breaking here (hyphen)
        HasNoBreak: bool                    // Whether noBreak content was added (needs removal if breaking)
    }

    let breakParagraph (params': LineBreakParams) (items: HItem list) : BreakResult =
        let items = Array.ofList items
        if items.Length = 0 then
            { Lines = []; TotalDemerits = 0.0; Ratios = []; TrackingAdjustments = []; GlyphScales = [] }
        else
            let mutable lines : HItem list list = []
            let mutable idx = 0

            while idx < items.Length do
                // Build a line starting from idx
                let mutable lineItems : HItem list = []
                let mutable lineWidth = 0.0<pt>
                let mutable lastBreak : BreakOpp option = None
                let mutable j = idx
                let mutable lineFull = false

                // Scan forward, tracking break opportunities
                while j < items.Length && not lineFull do
                    let item = items.[j]

                    match item with
                    | HItemGlue g ->
                        // Glue is a break opportunity (break AFTER the glue)
                        let newWidth = lineWidth + g.Width
                        if newWidth <= params'.LineWidth || lineItems.IsEmpty then
                            lineItems <- item :: lineItems
                            lineWidth <- newWidth
                            lastBreak <- Some { Index = j + 1; ItemsBefore = lineItems; WidthBefore = lineWidth; PreBreak = None; HasNoBreak = false }
                            j <- j + 1
                        else
                            lineFull <- true

                    | HItemDiscretionary (preBreak, _, noBreak) ->
                        // Discretionary is a break opportunity
                        // noBreak content is shown if we don't break here
                        let nbWidth = noBreak |> Option.map Box.width |> Option.defaultValue 0.0<pt>
                        let newWidth = lineWidth + nbWidth
                        if newWidth <= params'.LineWidth || lineItems.IsEmpty then
                            // Add noBreak content to line (if any)
                            let hasNoBreak = noBreak.IsSome
                            match noBreak with
                            | Some nb -> lineItems <- HItemBox nb :: lineItems
                            | None -> ()
                            lineWidth <- newWidth
                            // Track break point - if we break here, we use preBreak instead
                            lastBreak <- Some { Index = j + 1; ItemsBefore = lineItems; WidthBefore = lineWidth; PreBreak = preBreak; HasNoBreak = hasNoBreak }
                            j <- j + 1
                        else
                            lineFull <- true

                    | HItemPenalty p when p.Value < infinity ->
                        // Penalty allows a break
                        lastBreak <- Some { Index = j + 1; ItemsBefore = lineItems; WidthBefore = lineWidth; PreBreak = None; HasNoBreak = false }
                        j <- j + 1

                    | _ ->
                        // Regular box
                        let itemWidth = HItem.width item
                        let newWidth = lineWidth + itemWidth
                        if newWidth <= params'.LineWidth || lineItems.IsEmpty then
                            lineItems <- item :: lineItems
                            lineWidth <- newWidth
                            j <- j + 1
                        else
                            lineFull <- true

                // Determine where to actually break
                if not lineFull then
                    // Reached end of items - use everything we collected
                    let finalLine = List.rev lineItems
                    if not finalLine.IsEmpty then
                        // Trim trailing glue from last line
                        let trimmed = finalLine |> List.rev |> List.skipWhile (function HItemGlue _ -> true | _ -> false) |> List.rev
                        if not trimmed.IsEmpty then
                            lines <- trimmed :: lines
                    idx <- items.Length
                else
                    // Line is full - break at last opportunity
                    match lastBreak with
                    | Some brk ->
                        let lineContent =
                            match brk.PreBreak with
                            | Some pb ->
                                // Breaking at discretionary - add preBreak (hyphen)
                                // If there was noBreak content, remove it first
                                let base' =
                                    if brk.HasNoBreak then
                                        match brk.ItemsBefore with
                                        | HItemBox _ :: rest -> rest  // Remove the noBreak box
                                        | other -> other
                                    else
                                        brk.ItemsBefore
                                List.rev (HItemBox pb :: base')
                            | None ->
                                // Breaking at glue - trim trailing glue
                                brk.ItemsBefore |> List.rev |> List.rev
                                |> List.skipWhile (function HItemGlue _ -> true | _ -> false)
                                |> List.rev
                        if not lineContent.IsEmpty then
                            lines <- lineContent :: lines
                        idx <- brk.Index
                    | None ->
                        // No break opportunity - force break (shouldn't happen often)
                        let lineContent = List.rev lineItems
                        if not lineContent.IsEmpty then
                            lines <- lineContent :: lines
                        idx <- j

            let lines = List.rev lines
            let lineCount = List.length lines

            // Calculate ratios, tracking adjustments, and glyph scales - justify all lines except the last one
            let ratiosTrackingScales =
                lines |> List.mapi (fun i line ->
                    if i < lineCount - 1 && params'.Alignment = Justified then
                        calculateRatioWithExpansion params'.LineWidth params'.Tracking params'.FontExpansion line
                    else (0.0, 0.0<pt>, 1.0))

            let ratios = ratiosTrackingScales |> List.map (fun (r, _, _) -> r)
            let trackingAdjustments = ratiosTrackingScales |> List.map (fun (_, t, _) -> t)
            let glyphScales = ratiosTrackingScales |> List.map (fun (_, _, s) -> s)

            { Lines = lines; TotalDemerits = 0.0; Ratios = ratios; TrackingAdjustments = trackingAdjustments; GlyphScales = glyphScales }

/// Build lines from break result
module BuildLines =
    /// Hanging punctuation configuration
    type HangingPunctuationConfig = {
        Enabled: bool
        /// Amount to hang opening punctuation (0.0-1.0 = fraction of character width)
        OpeningHang: float
        /// Amount to hang closing punctuation (0.0-1.0 = fraction of character width)
        ClosingHang: float
    }

    module HangingPunctuationConfig =
        let disabled = { Enabled = false; OpeningHang = 0.0; ClosingHang = 0.0 }
        let defaults = { Enabled = true; OpeningHang = 1.0; ClosingHang = 0.7 }

    /// Check if text starts with opening punctuation or round characters (optical protrusion)
    let private getOpeningPunctHangRatio (text: string) : float =
        if text.Length = 0 then 0.0
        else
            match text.[0] with
            | '"' | '\'' | '"' | ''' | '«' | '„' | '‚' | '(' | '[' | '{' -> 1.0  // Full hang
            // Optical protrusion for round characters (microtype-style)
            | 'O' | 'C' | 'G' | 'Q' | 'D' -> 0.05  // 5% protrusion for uppercase
            | 'o' | 'c' | 'e' | 'd' | 'q' -> 0.03  // 3% protrusion for lowercase
            | _ -> 0.0

    /// Check if text ends with closing punctuation or round characters (optical protrusion)
    let private getClosingPunctHangRatio (text: string) : float =
        if text.Length = 0 then 0.0
        else
            match text.[text.Length - 1] with
            | '"' | '\'' | '"' | ''' | '»' | ')' | ']' | '}' -> 1.0  // Full hang
            | '-' | '–' | '—' -> 1.0  // Hyphens and dashes
            | '.' | ',' -> 0.7  // Partial hang for period/comma
            | ':' | ';' -> 0.5  // Less hang for colon/semicolon
            // Optical protrusion for round characters (microtype-style)
            | 'O' | 'C' | 'G' | 'Q' | 'D' -> 0.05  // 5% protrusion for uppercase
            | 'o' | 'c' | 'e' | 'd' | 'q' -> 0.03  // 3% protrusion for lowercase
            | _ -> 0.0

    /// Get text from a content box if possible
    let rec private getBoxText (box: Box) : string option =
        match box with
        | Box.Content (content, _, _, _) ->
            match content with
            | Text run -> Some run.Text
            | StyledText (run, _) -> Some run.Text
            | _ -> None
        | Box.HBox (items, _, _, _) ->
            // Get text from first non-empty item
            items |> List.tryPick (function
                | HItemBox b -> getBoxText b
                | _ -> None)
        | Box.Kern _ -> None
        | Box.Cell (content, _, _, _, _, _, _, _, _) -> getBoxText content
        | Box.VBox _ -> None
        | Box.Rotated (content, _) -> getBoxText content

    /// Get text from last box in list
    let rec private getLastBoxText (box: Box) : string option =
        match box with
        | Box.Content (content, _, _, _) ->
            match content with
            | Text run -> Some run.Text
            | StyledText (run, _) -> Some run.Text
            | _ -> None
        | Box.HBox (items, _, _, _) ->
            // Get text from last non-empty item (reversed search)
            items |> List.rev |> List.tryPick (function
                | HItemBox b -> getLastBoxText b
                | _ -> None)
        | Box.Kern _ -> None
        | Box.Cell (content, _, _, _, _, _, _, _, _) -> getLastBoxText content
        | Box.VBox _ -> None
        | Box.Rotated (content, _) -> getLastBoxText content

    /// Get width of first character in box (approximate)
    let rec private getFirstCharWidth (box: Box) : float<pt> =
        match box with
        | Box.Content (content, w, _, _) ->
            match content with
            | Text run when run.Glyphs.Length > 0 -> run.Glyphs.[0].Advance
            | StyledText (run, _) when run.Glyphs.Length > 0 -> run.Glyphs.[0].Advance
            | _ -> 0.0<pt>
        | Box.HBox (items, _, _, _) ->
            items |> List.tryPick (function
                | HItemBox b ->
                    let w = getFirstCharWidth b
                    if w > 0.0<pt> then Some w else None
                | _ -> None)
            |> Option.defaultValue 0.0<pt>
        | _ -> 0.0<pt>

    /// Get width of last character in box (approximate)
    let rec private getLastCharWidth (box: Box) : float<pt> =
        match box with
        | Box.Content (content, w, _, _) ->
            match content with
            | Text run when run.Glyphs.Length > 0 -> run.Glyphs.[run.Glyphs.Length - 1].Advance
            | StyledText (run, _) when run.Glyphs.Length > 0 -> run.Glyphs.[run.Glyphs.Length - 1].Advance
            | _ -> 0.0<pt>
        | Box.HBox (items, _, _, _) ->
            items |> List.rev |> List.tryPick (function
                | HItemBox b ->
                    let w = getLastCharWidth b
                    if w > 0.0<pt> then Some w else None
                | _ -> None)
            |> Option.defaultValue 0.0<pt>
        | _ -> 0.0<pt>

    /// Apply tracking adjustment by inserting small kerns between text boxes
    let private applyTracking (tracking: float<pt>) (items: HItem list) : HItem list =
        if tracking = 0.0<pt> then items
        else
            // Insert tracking kern after each text box (except the last)
            let mutable result = []
            let mutable prevWasText = false
            for item in items do
                let isText =
                    match item with
                    | HItemBox (Box.Content (Text _, _, _, _)) -> true
                    | HItemBox (Box.Content (StyledText _, _, _, _)) -> true
                    | _ -> false

                // Insert kern before this text box if previous was also text
                if prevWasText && isText then
                    result <- result @ [HItemBox (Box.Kern tracking)]

                result <- result @ [item]
                prevWasText <- isText
            result

    /// Apply glyph scale to text boxes by setting HorizontalScale on ShapedRun
    /// This enables true PDF-level horizontal glyph scaling
    let private applyGlyphScale (scale: float) (items: HItem list) : HItem list =
        if abs(scale - 1.0) < 0.001 then items
        else
            items |> List.map (function
                | HItemBox (Box.Content (Text run, width, height, depth)) ->
                    // Set horizontal scale on the run and adjust box width
                    let scaledRun = { run with HorizontalScale = scale }
                    let scaledWidth = width * scale
                    HItemBox (Box.Content (Text scaledRun, scaledWidth, height, depth))
                | HItemBox (Box.Content (StyledText (run, style), width, height, depth)) ->
                    // Set horizontal scale on the run and adjust box width
                    let scaledRun = { run with HorizontalScale = scale }
                    let scaledWidth = width * scale
                    HItemBox (Box.Content (StyledText (scaledRun, style), scaledWidth, height, depth))
                | other -> other)

    let buildLineWithHangingTrackingAndScale (config: HangingPunctuationConfig) (targetWidth: float<pt>) (ratio: float) (tracking: float<pt>) (glyphScale: float) (items: HItem list) : Box =
        // Adjust glue widths
        let adjustedItems =
            items |> List.map (function
                | HItemGlue g ->
                    let adjustedWidth = Glue.computeWidth ratio 0 g
                    HItemGlue { g with Width = adjustedWidth }
                | other -> other)

        // Apply glyph scaling
        let scaledItems = applyGlyphScale glyphScale adjustedItems

        // Apply tracking adjustments
        let trackedItems = applyTracking tracking scaledItems

        // Apply hanging punctuation if enabled
        let finalItems =
            if config.Enabled then
                // Check for opening punctuation at start
                let openingKern =
                    trackedItems |> List.tryHead |> Option.bind (function
                        | HItemBox b ->
                            match getBoxText b with
                            | Some text ->
                                let hangRatio = getOpeningPunctHangRatio text
                                if hangRatio > 0.0 then
                                    let charWidth = getFirstCharWidth b
                                    let hangAmount = charWidth * hangRatio * config.OpeningHang
                                    if hangAmount > 0.0<pt> then Some (Box.Kern (-hangAmount))
                                    else None
                                else None
                            | None -> None
                        | _ -> None)

                // Check for closing punctuation at end
                let closingKern =
                    trackedItems |> List.tryLast |> Option.bind (function
                        | HItemBox b ->
                            match getLastBoxText b with
                            | Some text ->
                                let hangRatio = getClosingPunctHangRatio text
                                if hangRatio > 0.0 then
                                    let charWidth = getLastCharWidth b
                                    let hangAmount = charWidth * hangRatio * config.ClosingHang
                                    if hangAmount > 0.0<pt> then Some (Box.Kern (-hangAmount))
                                    else None
                                else None
                            | None -> None
                        | _ -> None)

                // Insert kerns
                let withOpening =
                    match openingKern with
                    | Some kern -> HItemBox kern :: trackedItems
                    | None -> trackedItems

                let withClosing =
                    match closingKern with
                    | Some kern -> withOpening @ [HItemBox kern]
                    | None -> withOpening

                withClosing
            else
                trackedItems

        let width = finalItems |> List.sumBy HItem.width
        let height = finalItems |> List.map HItem.height |> List.fold max 0.0<pt>
        let depth = finalItems |> List.map HItem.depth |> List.fold max 0.0<pt>
        Box.HBox (finalItems, targetWidth, height, depth)

    let buildLineWithHangingAndTracking (config: HangingPunctuationConfig) (targetWidth: float<pt>) (ratio: float) (tracking: float<pt>) (items: HItem list) : Box =
        buildLineWithHangingTrackingAndScale config targetWidth ratio tracking 1.0 items

    let buildLineWithHanging (config: HangingPunctuationConfig) (targetWidth: float<pt>) (ratio: float) (items: HItem list) : Box =
        buildLineWithHangingAndTracking config targetWidth ratio 0.0<pt> items

    let buildLine (targetWidth: float<pt>) (ratio: float) (items: HItem list) : Box =
        buildLineWithHanging HangingPunctuationConfig.disabled targetWidth ratio items

    /// Zip 4 lists together
    let private zip4 l1 l2 l3 l4 =
        List.zip l1 (List.zip l2 (List.zip l3 l4))
        |> List.map (fun (a, (b, (c, d))) -> (a, b, c, d))

    let buildLines (targetWidth: float<pt>) (result: BreakResult) : Box list =
        zip4 result.Lines result.Ratios result.TrackingAdjustments result.GlyphScales
        |> List.map (fun (items, ratio, tracking, scale) ->
            buildLineWithHangingTrackingAndScale HangingPunctuationConfig.disabled targetWidth ratio tracking scale items)

    let buildLinesWithHanging (config: HangingPunctuationConfig) (targetWidth: float<pt>) (result: BreakResult) : Box list =
        zip4 result.Lines result.Ratios result.TrackingAdjustments result.GlyphScales
        |> List.map (fun (items, ratio, tracking, scale) ->
            buildLineWithHangingTrackingAndScale config targetWidth ratio tracking scale items)
