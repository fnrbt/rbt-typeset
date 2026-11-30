/// Page layout and breaking
namespace Rbt.Typeset.Pages

open Rbt.Typeset
open Rbt.Typeset.Boxes

/// Page geometry
type PageGeometry = {
    Width: float<pt>
    Height: float<pt>
    MarginTop: float<pt>
    MarginBottom: float<pt>
    MarginLeft: float<pt>
    MarginRight: float<pt>
}

module PageSize =
    let letter = {
        Width = 612.0<pt>; Height = 792.0<pt>
        MarginTop = 72.0<pt>; MarginBottom = 72.0<pt>
        MarginLeft = 72.0<pt>; MarginRight = 72.0<pt>
    }

    let letterLandscape = {
        Width = 792.0<pt>; Height = 612.0<pt>
        MarginTop = 54.0<pt>; MarginBottom = 54.0<pt>
        MarginLeft = 72.0<pt>; MarginRight = 72.0<pt>
    }

    let a4 = {
        Width = 595.0<pt>; Height = 842.0<pt>
        MarginTop = 72.0<pt>; MarginBottom = 72.0<pt>
        MarginLeft = 72.0<pt>; MarginRight = 72.0<pt>
    }

    let a4Landscape = {
        Width = 842.0<pt>; Height = 595.0<pt>
        MarginTop = 54.0<pt>; MarginBottom = 54.0<pt>
        MarginLeft = 72.0<pt>; MarginRight = 72.0<pt>
    }

    let contentWidth page = page.Width - page.MarginLeft - page.MarginRight
    let contentHeight page = page.Height - page.MarginTop - page.MarginBottom

/// Running content
type RunningContent = {
    Height: float<pt>
    Distance: float<pt>
    Build: int -> int -> Box
}

/// Corner position for overlays
type Corner =
    | TopLeft
    | TopRight
    | BottomLeft
    | BottomRight

/// Overlay position
type OverlayPosition =
    /// Position at a corner with offset
    | AtCorner of corner: Corner * offsetX: float<pt> * offsetY: float<pt>
    /// Absolute position from bottom-left
    | Absolute of x: float<pt> * y: float<pt>
    /// Center of page
    | PageCenter

/// Page overlay - content at a specific position
type PageOverlay = {
    Position: OverlayPosition
    Content: int -> int -> Box  // pageNum -> totalPages -> Box
}

/// Page template
type PageTemplate = {
    Geometry: PageGeometry
    Header: RunningContent option
    Footer: RunningContent option
    FirstPageHeader: RunningContent option
    FirstPageFooter: RunningContent option
    EvenPageHeader: RunningContent option
    EvenPageFooter: RunningContent option
    /// Overlays on all pages
    Overlays: PageOverlay list
    /// Overlays only on first page
    FirstPageOverlays: PageOverlay list
}

module PageTemplate =
    let defaults = {
        Geometry = PageSize.letter
        Header = None
        Footer = None
        FirstPageHeader = None
        FirstPageFooter = None
        EvenPageHeader = None
        EvenPageFooter = None
        Overlays = []
        FirstPageOverlays = []
    }

    let withGeometry geom t = { t with Geometry = geom }

    let withOverlay overlay t = { t with Overlays = overlay :: t.Overlays }

    let withFirstPageOverlay overlay t = { t with FirstPageOverlays = overlay :: t.FirstPageOverlays }

    /// Add a watermark overlay (centered, rotated text)
    let withWatermark (shaper: Shaping.IShaper) (text: string) (fontName: string) (fontSize: float<pt>) (color: Color) (angle: float) t =
        let overlay = {
            Position = PageCenter
            Content = fun _ _ ->
                let run = shaper.Shape text fontName fontSize
                let textBox = Box.text run
                let coloredBox = Box.styledText { Boxes.InlineStyle.none with Color = Some color } run
                Box.rotated angle coloredBox
        }
        withOverlay overlay t

/// Running content helpers
module RunningContent =
    open Rbt.Typeset.Shaping

    /// Create a simple text-based running content (centered)
    let text (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (width: float<pt>) (getText: int -> int -> string) : RunningContent =
        let height = fontSize * 1.5
        {
            Height = height
            Distance = 36.0<pt>
            Build = fun pageNum totalPages ->
                let text = getText pageNum totalPages
                let run = shaper.Shape text fontName fontSize
                let textBox = Box.text run
                let textWidth = Box.width textBox
                // Center the text
                let leftPad = (width - textWidth) / 2.0
                let items = [
                    HItemBox (Box.Kern leftPad)
                    HItemBox textBox
                ]
                Box.HBox (items, width, Box.height textBox, Box.depth textBox)
        }

    /// Page number footer (e.g., "Page 1 of 10")
    let pageNumberFooter (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (width: float<pt>) : RunningContent =
        text shaper fontName fontSize width (fun pageNum totalPages ->
            sprintf "Page %d of %d" pageNum totalPages)

    /// Simple page number footer (e.g., "1")
    let simplePageNumber (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (width: float<pt>) : RunningContent =
        text shaper fontName fontSize width (fun pageNum _ ->
            sprintf "%d" pageNum)

    /// Left-aligned running content
    let leftText (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (width: float<pt>) (getText: int -> int -> string) : RunningContent =
        let height = fontSize * 1.5
        {
            Height = height
            Distance = 36.0<pt>
            Build = fun pageNum totalPages ->
                let text = getText pageNum totalPages
                let run = shaper.Shape text fontName fontSize
                let textBox = Box.text run
                Box.HBox ([HItemBox textBox], width, Box.height textBox, Box.depth textBox)
        }

    /// Right-aligned running content
    let rightText (shaper: IShaper) (fontName: string) (fontSize: float<pt>) (width: float<pt>) (getText: int -> int -> string) : RunningContent =
        let height = fontSize * 1.5
        {
            Height = height
            Distance = 36.0<pt>
            Build = fun pageNum totalPages ->
                let text = getText pageNum totalPages
                let run = shaper.Shape text fontName fontSize
                let textBox = Box.text run
                let textWidth = Box.width textBox
                let leftPad = width - textWidth
                let items = [
                    HItemBox (Box.Kern leftPad)
                    HItemBox textBox
                ]
                Box.HBox (items, width, Box.height textBox, Box.depth textBox)
        }

/// A completed page
type Page = {
    Content: PositionedBox list
    PageNumber: int
    SectionPageNumber: int
    PageFormat: Boxes.PageNumberFormat
    Template: PageTemplate
}

module Page =
    /// Get the formatted page number string
    let formattedNumber (page: Page) : string =
        Boxes.PageNumberFormat.format page.PageFormat page.PageNumber

/// Page break params
type PageBreakParams = {
    Template: PageTemplate
    WidowPenalty: float
    OrphanPenalty: float
}

module PageBreakParams =
    let defaults = {
        Template = PageTemplate.defaults
        WidowPenalty = 150.0
        OrphanPenalty = 150.0
    }

/// Page breaking
module PageBreaker =
    let contentHeight (template: PageTemplate) : float<pt> =
        PageSize.contentHeight template.Geometry

    /// A margin note with its anchor Y position
    type private MarginNoteAnchor = {
        Content: Box
        Side: MarginSide
        AnchorY: float<pt>
    }

    type private PageFootnoteAnchor = {
        Content: Box
    }

    let breakPages (params': PageBreakParams) (items: VItem list) : Page list =
        let template = params'.Template
        let geometry = template.Geometry
        let baseTargetHeight = contentHeight template

        // Calculate margin widths for notes
        let leftMarginWidth = geometry.MarginLeft - 12.0<pt>  // Leave some padding
        let rightMarginWidth = geometry.MarginRight - 12.0<pt>

        let mutable pages : Page list = []
        let mutable currentPageItems : VItem list = []
        let mutable currentMarginNotes : MarginNoteAnchor list = []
        let mutable currentPageFootnotes : PageFootnoteAnchor list = []
        let mutable currentTopFloats : Box list = []
        let mutable currentBottomFloats : Box list = []
        let mutable currentPlaced : PositionedBox list = []
        let mutable currentHeight = 0.0<pt>
        let mutable pageNum = 1
        let mutable sectionPageNum = 1
        let mutable currentTemplate = template
        // Track table headers for repetition across page breaks
        let mutable pendingTableHeaders : Box list = []
        let mutable lastItemWasTableRow = false
        // Track page number reset/format for next page
        let mutable pendingPageNumReset : int option = None
        let mutable currentPageFormat = Boxes.Arabic
        let mutable pendingExplicitBlankPage = false

        // Calculate height taken by floats
        let floatHeight (floats: Box list) =
            floats |> List.sumBy Box.totalHeight

        let pageFootnoteHeight () =
            currentPageFootnotes |> List.sumBy (fun note -> Box.totalHeight note.Content)

        // Effective target height considering floats
        let effectiveTargetHeight () =
            baseTargetHeight - floatHeight currentTopFloats - floatHeight currentBottomFloats - pageFootnoteHeight ()

        let finishPage forceBlank =
            let hasBoxContent =
                currentPageItems |> List.exists (function VItemBox _ | VItemTableRow _ -> true | _ -> false)
            if forceBlank || hasBoxContent || not currentMarginNotes.IsEmpty || not currentPageFootnotes.IsEmpty || not currentTopFloats.IsEmpty || not currentBottomFloats.IsEmpty || not currentPlaced.IsEmpty then
                let contentStartY = geometry.Height - geometry.MarginTop
                let topFloatHeight = floatHeight currentTopFloats
                let bottomFloatHeight = floatHeight currentBottomFloats

                // Position top floats at the very top
                let mutable y = contentStartY
                let topFloatBoxes =
                    currentTopFloats
                    |> List.rev
                    |> List.collect (fun box ->
                        y <- y - Box.height box
                        let result = [{ Box = box; X = geometry.MarginLeft; Y = y; ZIndex = None }]
                        y <- y - Box.depth box
                        result)

                // Position main content below top floats
                let positioned =
                    currentPageItems
                    |> List.rev
                    |> List.collect (fun item ->
                        match item with
                        | VItemBox b ->
                            y <- y - Box.height b
                            let result = [{ Box = b; X = geometry.MarginLeft; Y = y; ZIndex = None }]
                            y <- y - Box.depth b
                            result
                        | VItemTableRow (row, _, _) ->
                            y <- y - Box.height row
                            let result = [{ Box = row; X = geometry.MarginLeft; Y = y; ZIndex = None }]
                            y <- y - Box.depth row
                            result
                        | VItemGlue g ->
                            y <- y - g.Width
                            []
                        | VItemPenalty _ -> []
                        | VItemMarginNote _ -> []  // Margin notes handled separately
                        | VItemPageFootnote _ -> []  // Page footnotes handled separately
                        | VItemFloat _ -> []  // Floats handled separately
                        | VItemResetPageNumber _ -> []  // Control items don't produce boxes
                        | VItemSetPageFormat _
                        | VItemSetPageGeometry _ -> []
                        | VItemSetRunningContent _
                        | VItemSetRunningContentDynamic _ -> []
                        | VItemPlaced _ -> [])

                // Position bottom floats at the very bottom
                let bottomY = geometry.MarginBottom + bottomFloatHeight
                let mutable by = bottomY
                let bottomFloatBoxes =
                    currentBottomFloats
                    |> List.rev
                    |> List.collect (fun box ->
                        by <- by - Box.depth box
                        by <- by - Box.height box
                        let result = [{ Box = box; X = geometry.MarginLeft; Y = by; ZIndex = None }]
                        result)

                let mutable fy = geometry.MarginBottom + bottomFloatHeight + pageFootnoteHeight ()
                let pageFootnoteBoxes =
                    currentPageFootnotes
                    |> List.rev
                    |> List.collect (fun note ->
                        fy <- fy - Box.depth note.Content
                        fy <- fy - Box.height note.Content
                        [{ Box = note.Content; X = geometry.MarginLeft; Y = fy; ZIndex = None }])

                // Position margin notes
                // Sort by anchor Y (top to bottom) and handle overlapping
                let sortedLeftNotes =
                    currentMarginNotes
                    |> List.filter (fun n -> n.Side = LeftMargin)
                    |> List.sortByDescending (fun n -> n.AnchorY)

                let sortedRightNotes =
                    currentMarginNotes
                    |> List.filter (fun n -> n.Side = RightMargin)
                    |> List.sortByDescending (fun n -> n.AnchorY)

                // Position notes avoiding overlap
                let positionNotes (notes: MarginNoteAnchor list) (xPos: float<pt>) : PositionedBox list =
                    let mutable lastBottom = geometry.Height  // Start above page
                    notes |> List.map (fun note ->
                        let noteHeight = Box.height note.Content + Box.depth note.Content
                        // Try to place at anchor Y, but don't overlap with previous note
                        let targetY = note.AnchorY
                        let actualY = min targetY (lastBottom - noteHeight - 4.0<pt>)  // 4pt gap between notes
                        lastBottom <- actualY
                        { Box = note.Content; X = xPos; Y = actualY; ZIndex = None })

                let leftNoteBoxes = positionNotes sortedLeftNotes 6.0<pt>  // 6pt from left edge
                let rightNoteBoxes = positionNotes sortedRightNotes (geometry.Width - geometry.MarginRight + 6.0<pt>)

                let allContent =
                    topFloatBoxes @ positioned @ bottomFloatBoxes @ pageFootnoteBoxes @ leftNoteBoxes @ rightNoteBoxes @ List.rev currentPlaced
                    |> List.mapi (fun index box -> index, box)
                    |> List.sortBy (fun (index, box) -> box.ZIndex |> Option.defaultValue 0, index)
                    |> List.map snd

                pages <- { Content = allContent; PageNumber = pageNum; SectionPageNumber = sectionPageNum; PageFormat = currentPageFormat; Template = currentTemplate } :: pages
                // Apply pending page number reset, or increment
                match pendingPageNumReset with
                | Some newNum ->
                    pageNum <- newNum
                    pendingPageNumReset <- None
                | None ->
                    pageNum <- pageNum + 1
                sectionPageNum <- sectionPageNum + 1
                currentPageItems <- []
                currentMarginNotes <- []
                currentPageFootnotes <- []
                currentTopFloats <- []
                currentBottomFloats <- []
                currentPlaced <- []
                currentHeight <- 0.0<pt>

        // Keep-with-next: a +infinity penalty binds the boxes before it (a heading's lines,
        // past its space-after glue) to the first box after it. The breaker is greedy, so it
        // looks ahead: at the group's first item it breaks early if the group won't fit.
        let itemsArr = items |> List.toArray
        let keepGroups = System.Collections.Generic.Dictionary<int, float<pt>>()
        let isGlue i = match itemsArr.[i] with VItemGlue _ -> true | _ -> false
        let isBox i = match itemsArr.[i] with VItemBox _ -> true | _ -> false
        for k in 0 .. itemsArr.Length - 1 do
            match itemsArr.[k] with
            | VItemPenalty p when System.Double.IsPositiveInfinity p.Value ->
                let mutable last = k - 1
                while last >= 0 && isGlue last do last <- last - 1
                let mutable start = last
                while start >= 1 && isBox (start - 1) do start <- start - 1
                let mutable next = k + 1
                while next < itemsArr.Length
                      && (match itemsArr.[next] with
                          | VItemGlue _ -> true
                          | VItemPenalty q -> q.Value > -infinity
                          | _ -> false) do
                    next <- next + 1
                let followedByBox =
                    next < itemsArr.Length && (match itemsArr.[next] with VItemBox _ | VItemTableRow _ -> true | _ -> false)
                if last >= 0 && isBox last && followedByBox then
                    let height = [ start .. next ] |> List.sumBy (fun i -> VItem.height itemsArr.[i])
                    match keepGroups.TryGetValue start with
                    | true, existing when existing >= height -> ()
                    | _ -> keepGroups[start] <- height
            | _ -> ()

        for index in 0 .. itemsArr.Length - 1 do
            let item = itemsArr.[index]
            let itemHeight = VItem.height item

            match keepGroups.TryGetValue index with
            | true, groupHeight when not currentPageItems.IsEmpty
                                     && currentHeight + groupHeight > effectiveTargetHeight ()
                                     && groupHeight <= baseTargetHeight ->
                match currentPageItems |> List.tryHead with
                | Some (VItemTableRow (_, headers, _)) when not headers.IsEmpty -> pendingTableHeaders <- headers
                | _ -> pendingTableHeaders <- []
                lastItemWasTableRow <- false
                finishPage false
            | _ -> ()

            let forcedBreak =
                match item with
                | VItemPenalty p -> p.Value <= -infinity
                | _ -> false

            if forcedBreak then
                // Check if we're in a table when finishing the page
                match currentPageItems |> List.tryHead with
                | Some (VItemTableRow (_, headers, _)) when not headers.IsEmpty ->
                    pendingTableHeaders <- headers
                | _ ->
                    pendingTableHeaders <- []
                lastItemWasTableRow <- false
                finishPage false
                pendingExplicitBlankPage <- true
            else
                if currentHeight + itemHeight > effectiveTargetHeight () && not currentPageItems.IsEmpty && not (match item with VItemTableRow _ -> true | _ -> false) then
                    // Check if we're in a table when finishing the page
                    match currentPageItems |> List.tryHead with
                    | Some (VItemTableRow (_, headers, _)) when not headers.IsEmpty ->
                        pendingTableHeaders <- headers
                    | _ ->
                        pendingTableHeaders <- []
                    lastItemWasTableRow <- false
                    finishPage false

                match item with
                | VItemPenalty _ -> ()
                | VItemMarginNote (content, side) ->
                    // Record the margin note with current Y position as anchor
                    let anchorY = (geometry.Height - geometry.MarginTop) - currentHeight
                    currentMarginNotes <- { Content = content; Side = side; AnchorY = anchorY } :: currentMarginNotes
                | VItemPageFootnote content ->
                    currentPageFootnotes <- { Content = content } :: currentPageFootnotes
                | VItemFloat (content, position) ->
                    // Add float to appropriate list
                    match position with
                    | FloatTop -> currentTopFloats <- content :: currentTopFloats
                    | FloatBottom -> currentBottomFloats <- content :: currentBottomFloats
                | VItemTableRow (row, headers, canSplit) ->
                    let headersToInsert () =
                        if not pendingTableHeaders.IsEmpty then pendingTableHeaders
                        elif not lastItemWasTableRow then headers
                        else []

                    let headerHeight boxes = boxes |> List.sumBy Box.totalHeight
                    let requiredHeight = itemHeight + headerHeight (headersToInsert ())

                    if currentHeight + requiredHeight > effectiveTargetHeight () && not currentPageItems.IsEmpty then
                        pendingTableHeaders <- headers
                        lastItemWasTableRow <- false
                        finishPage false

                    let headersForPage = headersToInsert ()
                    for headerBox in headersForPage do
                        let headerBoxHeight = Box.totalHeight headerBox
                        currentPageItems <- VItemBox headerBox :: currentPageItems
                        currentHeight <- currentHeight + headerBoxHeight
                    pendingTableHeaders <- []

                    currentPageItems <- item :: currentPageItems
                    currentHeight <- currentHeight + itemHeight
                    lastItemWasTableRow <- true
                    pendingExplicitBlankPage <- false
                | VItemResetPageNumber newNumber ->
                    // If a reset follows an explicit page break, it applies to the page about to start.
                    if currentPageItems.IsEmpty && currentPlaced.IsEmpty && currentMarginNotes.IsEmpty && currentPageFootnotes.IsEmpty && currentTopFloats.IsEmpty && currentBottomFloats.IsEmpty then
                        pageNum <- newNumber
                        pendingPageNumReset <- None
                    else
                        pendingPageNumReset <- Some newNumber
                | VItemSetPageFormat format ->
                    // Set page format (takes effect immediately for future pages)
                    currentPageFormat <- format
                | VItemSetPageGeometry (width, height, marginTop, marginBottom, marginLeft, marginRight) ->
                    currentTemplate <- { currentTemplate with Geometry = { Width = width; Height = height; MarginTop = marginTop; MarginBottom = marginBottom; MarginLeft = marginLeft; MarginRight = marginRight } }
                    if currentPageItems.IsEmpty && currentPlaced.IsEmpty && currentMarginNotes.IsEmpty && currentPageFootnotes.IsEmpty && currentTopFloats.IsEmpty && currentBottomFloats.IsEmpty then
                        sectionPageNum <- 1
                | VItemSetRunningContent (target, content, distance) ->
                    let running =
                        content
                        |> Option.map (fun box -> {
                            Height = Box.totalHeight box
                            Distance = distance
                            Build = fun _ _ -> box
                        })
                    currentTemplate <-
                        match target with
                        | RunningHeader -> { currentTemplate with Header = running }
                        | RunningFooter -> { currentTemplate with Footer = running }
                        | RunningFirstPageHeader -> { currentTemplate with FirstPageHeader = running }
                        | RunningFirstPageFooter -> { currentTemplate with FirstPageFooter = running }
                        | RunningEvenPageHeader -> { currentTemplate with EvenPageHeader = running }
                        | RunningEvenPageFooter -> { currentTemplate with EvenPageFooter = running }
                    if currentPageItems.IsEmpty && currentPlaced.IsEmpty && currentMarginNotes.IsEmpty && currentPageFootnotes.IsEmpty && currentTopFloats.IsEmpty && currentBottomFloats.IsEmpty then
                        sectionPageNum <- 1
                | VItemSetRunningContentDynamic (target, height, build, distance) ->
                    let running = Some { Height = height; Distance = distance; Build = build }
                    currentTemplate <-
                        match target with
                        | RunningHeader -> { currentTemplate with Header = running }
                        | RunningFooter -> { currentTemplate with Footer = running }
                        | RunningFirstPageHeader -> { currentTemplate with FirstPageHeader = running }
                        | RunningFirstPageFooter -> { currentTemplate with FirstPageFooter = running }
                        | RunningEvenPageHeader -> { currentTemplate with EvenPageHeader = running }
                        | RunningEvenPageFooter -> { currentTemplate with EvenPageFooter = running }
                    if currentPageItems.IsEmpty && currentPlaced.IsEmpty && currentMarginNotes.IsEmpty && currentPageFootnotes.IsEmpty && currentTopFloats.IsEmpty && currentBottomFloats.IsEmpty then
                        sectionPageNum <- 1
                | VItemPlaced (content, x, y, zIndex) ->
                    currentPlaced <- { Box = content; X = x; Y = y; ZIndex = zIndex } :: currentPlaced
                    pendingExplicitBlankPage <- false
                | _ ->
                    // Not a table row - clear pending headers
                    if not (List.isEmpty pendingTableHeaders) then
                        pendingTableHeaders <- []
                    currentPageItems <- item :: currentPageItems
                    currentHeight <- currentHeight + itemHeight
                    lastItemWasTableRow <- false
                    if itemHeight > 0.0<pt> then pendingExplicitBlankPage <- false

        finishPage pendingExplicitBlankPage
        List.rev pages
