/// Style system for typesetting
namespace Rbt.Typeset.Styles

open Rbt.Typeset
open Rbt.Typeset.Breaking

// Re-export Color and BorderStyle from Units for convenience
type Color = Rbt.Typeset.Color
type BorderStyle = Rbt.Typeset.BorderStyle

/// Re-export common colors
module Colors =
    let black = Rbt.Typeset.Colors.black
    let white = Rbt.Typeset.Colors.white
    let red = Rbt.Typeset.Colors.red
    let green = Rbt.Typeset.Colors.green
    let blue = Rbt.Typeset.Colors.blue
    let gray = Rbt.Typeset.Colors.gray
    let rgb = Rbt.Typeset.Colors.rgb
    let hex = Rbt.Typeset.Colors.hex

/// Text style properties
type TextStyle = {
    /// Font name (must match loaded fonts)
    FontName: string
    /// Font size in points
    FontSize: float<pt>
    /// Text color
    Color: Color
    /// Extra space between characters (tracking)
    Tracking: float<pt>
    /// Line height override (None = use font metrics)
    Leading: float<pt> option
    /// Multiplier applied to the resolved font metric line height
    LineHeightMultiplier: float option
}

/// Vertical alignment options
type VAlign =
    | Top
    | Middle
    | Bottom
    | Baseline

/// Paragraph style properties
type ParagraphStyle = {
    /// Text style for this paragraph
    Text: TextStyle
    /// Text alignment
    Alignment: Alignment
    /// First line indent
    FirstLineIndent: float<pt>
    /// Left indent for all lines
    LeftIndent: float<pt>
    /// Right indent for all lines
    RightIndent: float<pt>
    /// Space before paragraph
    SpaceBefore: float<pt>
    /// Space after paragraph
    SpaceAfter: float<pt>
    /// Background color behind each paragraph line box
    BackgroundColor: Color option
    /// Keep with next paragraph (don't break between)
    KeepWithNext: bool
    /// Keep all lines together (don't break within)
    KeepTogether: bool
}

/// List style properties
type ListStyle = {
    /// Text style for list items
    Text: TextStyle
    /// Bullet/number text for this level
    BulletText: string
    /// Width allocated for bullet/number
    BulletWidth: float<pt>
    /// Indent per nesting level
    IndentPerLevel: float<pt>
}

/// Table cell style
type TableCellStyle = {
    /// Text style
    Text: TextStyle
    /// Horizontal alignment
    Alignment: Alignment
    /// Vertical alignment
    VerticalAlign: VAlign
    /// Padding
    PaddingTop: float<pt>
    PaddingRight: float<pt>
    PaddingBottom: float<pt>
    PaddingLeft: float<pt>
    /// Background color
    BackgroundColor: Color option
    /// Borders
    BorderTop: BorderStyle option
    BorderRight: BorderStyle option
    BorderBottom: BorderStyle option
    BorderLeft: BorderStyle option
}

/// Padding values
type Padding = {
    Top: float<pt>
    Right: float<pt>
    Bottom: float<pt>
    Left: float<pt>
}

module Padding =
    let zero = { Top = 0.0<pt>; Right = 0.0<pt>; Bottom = 0.0<pt>; Left = 0.0<pt> }
    let all v = { Top = v; Right = v; Bottom = v; Left = v }
    let symmetric vertical horizontal = { Top = vertical; Right = horizontal; Bottom = vertical; Left = horizontal }
    let create top right bottom left = { Top = top; Right = right; Bottom = bottom; Left = left }

/// Container style (for boxed content with borders/background)
type ContainerStyle = {
    /// Background color
    Background: Color option
    /// Border on all sides (overridden by per-side borders)
    Border: BorderStyle option
    /// Top border
    BorderTop: BorderStyle option
    /// Right border
    BorderRight: BorderStyle option
    /// Bottom border
    BorderBottom: BorderStyle option
    /// Left border
    BorderLeft: BorderStyle option
    /// Padding inside the container
    Padding: Padding
}

module ContainerStyle =
    let empty = {
        Background = None
        Border = None
        BorderTop = None
        BorderRight = None
        BorderBottom = None
        BorderLeft = None
        Padding = Padding.zero
    }

    let withBackground color style = { style with Background = Some color }
    let withBorder border style = { style with Border = Some border }
    let withPadding padding style = { style with Padding = padding }

    /// Get effective border for a side (per-side overrides general)
    let effectiveBorderTop style = style.BorderTop |> Option.orElse style.Border
    let effectiveBorderRight style = style.BorderRight |> Option.orElse style.Border
    let effectiveBorderBottom style = style.BorderBottom |> Option.orElse style.Border
    let effectiveBorderLeft style = style.BorderLeft |> Option.orElse style.Border

/// Complete stylesheet
type StyleSheet = {
    /// Body text style
    Body: ParagraphStyle
    /// Heading 1
    Heading1: ParagraphStyle
    /// Heading 2
    Heading2: ParagraphStyle
    /// Heading 3
    Heading3: ParagraphStyle
    /// Block quote
    Quote: ParagraphStyle
    /// Code block
    Code: ParagraphStyle
    /// Bullet list
    ListBullet: ListStyle
    /// Numbered list
    ListNumber: ListStyle
    /// Table header
    TableHeader: TableCellStyle
    /// Table cell
    TableCell: TableCellStyle
}

/// Default styles
module DefaultStyles =
    let bodyText = {
        FontName = "Helvetica"
        FontSize = 10.0<pt>
        Color = Colors.black
        Tracking = 0.0<pt>
        Leading = None
        LineHeightMultiplier = None
    }

    let body = {
        Text = bodyText
        Alignment = Justified
        FirstLineIndent = 0.0<pt>
        LeftIndent = 0.0<pt>
        RightIndent = 0.0<pt>
        SpaceBefore = 0.0<pt>
        SpaceAfter = 6.0<pt>
        BackgroundColor = None
        KeepWithNext = false
        KeepTogether = false
    }

    let heading1Text = {
        bodyText with
            FontName = "Helvetica-Bold"
            FontSize = 18.0<pt>
    }

    let heading1 = {
        Text = heading1Text
        Alignment = RaggedRight
        FirstLineIndent = 0.0<pt>
        LeftIndent = 0.0<pt>
        RightIndent = 0.0<pt>
        SpaceBefore = 18.0<pt>
        SpaceAfter = 12.0<pt>
        BackgroundColor = None
        KeepWithNext = true
        KeepTogether = true
    }

    let heading2Text = {
        heading1Text with FontSize = 14.0<pt>
    }

    let heading2 = {
        heading1 with
            Text = heading2Text
            SpaceBefore = 14.0<pt>
            SpaceAfter = 8.0<pt>
    }

    let heading3Text = {
        heading1Text with FontSize = 12.0<pt>
    }

    let heading3 = {
        heading1 with
            Text = heading3Text
            SpaceBefore = 12.0<pt>
            SpaceAfter = 6.0<pt>
    }

    let quote = {
        body with
            LeftIndent = 36.0<pt>
            RightIndent = 36.0<pt>
    }

    let codeText = {
        bodyText with
            FontName = "Courier"
            FontSize = 9.0<pt>
    }

    let code = {
        body with
            Text = codeText
            Alignment = RaggedRight
    }

    let listBullet = {
        Text = bodyText
        BulletText = "\u2022"  // Bullet character
        BulletWidth = 18.0<pt>
        IndentPerLevel = 18.0<pt>
    }

    let listNumber = {
        Text = bodyText
        BulletText = "1."
        BulletWidth = 24.0<pt>
        IndentPerLevel = 24.0<pt>
    }

    let tableCellText = {
        bodyText with FontSize = 9.0<pt>
    }

    let tableCell = {
        Text = tableCellText
        Alignment = RaggedRight
        VerticalAlign = Top
        PaddingTop = 4.0<pt>
        PaddingRight = 6.0<pt>
        PaddingBottom = 4.0<pt>
        PaddingLeft = 6.0<pt>
        BackgroundColor = None
        BorderTop = None
        BorderRight = None
        BorderBottom = None
        BorderLeft = None
    }

    let tableHeaderText = {
        tableCellText with FontName = "Helvetica-Bold"
    }

    let tableHeader = {
        tableCell with
            Text = tableHeaderText
            BackgroundColor = Some (Colors.gray 0.9)
    }

    let defaults : StyleSheet = {
        Body = body
        Heading1 = heading1
        Heading2 = heading2
        Heading3 = heading3
        Quote = quote
        Code = code
        ListBullet = listBullet
        ListNumber = listNumber
        TableHeader = tableHeader
        TableCell = tableCell
    }

/// Style modification helpers
module TextStyle =
    let withFont font (style: TextStyle) = { style with FontName = font }
    let withSize size (style: TextStyle) = { style with FontSize = size }
    let withColor color (style: TextStyle) = { style with Color = color }
    let withBold (style: TextStyle) = { style with FontName = style.FontName + "-Bold" }
    let withItalic (style: TextStyle) = { style with FontName = style.FontName + "-Italic" }

module ParagraphStyle =
    let withText text (style: ParagraphStyle) = { style with Text = text }
    let withAlignment align (style: ParagraphStyle) = { style with Alignment = align }
    let withIndent indent (style: ParagraphStyle) = { style with FirstLineIndent = indent }
    let withSpacing before after (style: ParagraphStyle) = { style with SpaceBefore = before; SpaceAfter = after }
    let keepWithNext (style: ParagraphStyle) = { style with KeepWithNext = true }
    let keepTogether (style: ParagraphStyle) = { style with KeepTogether = true }
