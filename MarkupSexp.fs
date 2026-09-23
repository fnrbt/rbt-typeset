/// `.tyset` S-expression form of the markup tree.
///
///     (doc :title "Labels" :page (:width 612 :height 792 :margin 0) :font Inter
///       (place :x 13.5 :y 36 :w 189 :h 72 :pad (4 9 4 9) :valign middle
///         (p (span :bold true "SCOTT SCHULER POOL SERVICE"))
///         (p "8080 Hickam Ave.")))
///
/// A list is `(kind :key value ... child ...)`. Children are quoted strings or nested
/// lists; attribute values are numbers, `true`/`false`, bare symbols or quoted strings,
/// lists `(4 9 4 9)`, or keyed maps `(:width 612)`. Reading and printing are Rbt.Sexp;
/// this module only maps between its trees and markup nodes.
namespace Rbt.Typeset.Markup

open System
open System.Globalization
open System.Text.RegularExpressions
open Rbt.Sexp

module Sexp =

    let private width = 100

    let private tryNumber (s: string) =
        match Double.TryParse(s, NumberStyles.Float, CultureInfo.InvariantCulture) with
        | true, v when not (Double.IsNaN v || Double.IsInfinity v) -> Some v
        | _ -> None

    let private keyName (atom: string) = atom.Substring(1).Replace('-', '_')

    // ── Sx -> Node ──────────────────────────────────────────────────────────

    let private reader (parsed: Parsed) =
        let at (sx: Sx) =
            match parsed.TryPosition sx with
            | Some p -> $"line {p.Line}"
            | None -> "line ?"
        let fail sx message : 'a = raise (MarkupError(at sx, message))

        let rec attrOf (sx: Sx) : Attr =
            match sx with
            | SStr s -> Str s
            | SAtom "true" -> Bool true
            | SAtom "false" -> Bool false
            | SAtom a when Sexp.isKeyword a -> fail sx $"keyword {a} where a value was expected"
            | SAtom a ->
                match tryNumber a with
                | Some v -> Num (Node.canonicalNumber v)
                | None -> Str a
            | SList (SAtom k :: _ as items) when Sexp.isKeyword k -> Map (pairs items)
            | SList items -> List (items |> List.map attrOf)

        and pairs items =
            match items with
            | [] -> []
            | SAtom k :: value :: rest when Sexp.isKeyword k -> (keyName k, attrOf value) :: pairs rest
            | (SAtom k as key) :: [] when Sexp.isKeyword k -> fail key $"{k} has no value"
            | other :: _ -> fail other "expected :key value pairs"

        let rec nodeOf (sx: Sx) : Node =
            match sx with
            | SList (SAtom kind :: rest) when not (Sexp.isKeyword kind) ->
                let rec walk attrs children items =
                    match items with
                    | [] -> List.rev attrs, List.rev children
                    | SAtom k :: value :: tail when Sexp.isKeyword k -> walk ((keyName k, attrOf value) :: attrs) children tail
                    | (SAtom k as key) :: [] when Sexp.isKeyword k -> fail key $"{k} has no value"
                    | SStr s :: tail -> walk attrs (Text s :: children) tail
                    | (SList _ as child) :: tail -> walk attrs (Nested (nodeOf child) :: children) tail
                    | (SAtom a as atom) :: _ -> fail atom $"bare '{a}' in ({kind} ...): quote text as \"{a}\""
                let attrs, children = walk [] [] rest
                Node.create kind attrs children
            | other -> fail other "expected (kind ...)"

        nodeOf

    /// Parse a `.tyset` document: exactly one top-level node.
    let parse (input: string) : Node =
        let parsed =
            try Rbt.Sexp.Sexp.parseDocument input
            with SexpError (position, message) -> raise (MarkupError($"line {position.Line}", message))
        match parsed.Forms with
        | [ single ] -> reader parsed single
        | [] -> raise (MarkupError("line 1", "empty document"))
        | _ :: second :: _ ->
            let line = parsed.TryPosition second |> Option.map (fun p -> p.Line) |> Option.defaultValue 1
            raise (MarkupError($"line {line}", "expected a single top-level node"))

    // ── Node -> Sx ──────────────────────────────────────────────────────────

    let private bareSymbol = Regex(@"^[A-Za-z#][A-Za-z0-9#_.\-]*$", RegexOptions.Compiled)

    let private keyword (k: string) = SAtom (":" + k.Replace('_', '-'))

    let rec private attrSx (a: Attr) : Sx =
        match a with
        | Num v -> SAtom (v.ToString("0.####", CultureInfo.InvariantCulture))
        | Bool b -> SAtom (if b then "true" else "false")
        | Str s when bareSymbol.IsMatch s && s <> "true" && s <> "false" && (tryNumber s).IsNone -> SAtom s
        | Str s -> SStr s
        | List items -> SList (items |> List.map attrSx)
        | Map entries -> SList (entries |> List.collect (fun (k, v) -> [ keyword k; attrSx v ]))

    let rec toSx (node: Node) : Sx =
        SList [
            yield SAtom node.Kind
            for k, v in node.Attrs do
                yield keyword k
                yield attrSx v
            for child in node.Children do
                match child with
                | Text s -> yield SStr s
                | Nested n -> yield toSx n
        ]

    /// Canonical text: stable for a given tree, so it can be diffed and hashed.
    let print (node: Node) : string = Rbt.Sexp.Sexp.print width (toSx node) + "\n"
