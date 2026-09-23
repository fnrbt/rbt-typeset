/// Typeset markup: the evaluated, values-burned-in document tree. Scripts (Lua) evaluate
/// to it, `.tyset` S-expressions serialize it, and `Markup.Convert` lays it out. It is
/// pure data, so a stored tree re-renders identically without re-running anything.
namespace Rbt.Typeset.Markup

open System

/// An attribute value.
type Attr =
    | Num of float
    | Str of string
    | Bool of bool
    | List of Attr list
    /// Keyed sub-settings, e.g. `:page (:width 612 :height 792)`.
    | Map of (string * Attr) list

/// A node child: text, or a nested node.
type Child =
    | Text of string
    | Nested of Node

/// `Kind` is the builder name ("doc", "p", "place", ...). Attribute keys use Lua spelling
/// (`space_after`); the sexp form spells them `:space-after`.
and Node = {
    Kind: string
    Attrs: (string * Attr) list
    Children: Child list
}

exception MarkupError of path: string * message: string
    with override this.Message = $"{this.path}: {this.message}"

module Node =
    let create kind attrs children = { Kind = kind; Attrs = attrs; Children = children }

    let attr (name: string) (node: Node) =
        node.Attrs |> List.tryFind (fun (k, _) -> k = name) |> Option.map snd

    /// Canonical number: 4 decimal places, no negative zero. Applied when a tree is built,
    /// so printing and re-reading a tree reproduces it exactly.
    let canonicalNumber (n: float) =
        if Double.IsNaN n || Double.IsInfinity n then invalidArg "n" "markup numbers must be finite"
        let r = Math.Round(n, 4, MidpointRounding.AwayFromZero)
        if r = 0.0 then 0.0 else r
