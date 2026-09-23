namespace Rbt.Typeset.Lua

open System.IO
open Rbt.Lua
open Rbt.Lua.Host
open Rbt.Typeset.Markup

/// Lua front-end for Rbt.Typeset markup. Builders (prelude.lua) construct plain tables;
/// `toNode` burns an evaluated tree into a markup `Node`, which is the only thing that
/// needs to be kept — it renders without re-running the script.
///
/// Installed Lua API beyond the builders:
///   typeset.print(tree) -> string    canonical `.tyset` sexp
///   typeset.parse(sexp) -> tree      editable builder-shaped table
module TypesetLua =

    let prelude =
        use stream = System.Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("Rbt.Typeset.Lua.prelude.lua")
        use reader = new StreamReader(stream)
        reader.ReadToEnd()

    let private key (name: string) = Value.str name

    let private kindOf (t: LuaTable) =
        let v = t.Get(key "type")
        if v.Tag = Tag.Str then Some v.Str else None

    let private fail path message : 'a = raise (MarkupError(path, message))

    // ── Lua table -> Node ───────────────────────────────────────────────────

    let rec private attrOf path (v: Value) : Attr =
        match v.Tag with
        | Tag.Int -> Num (Node.canonicalNumber (float v.Int))
        | Tag.Float -> Num (Node.canonicalNumber v.Float)
        | Tag.Str -> Str v.Str
        | Tag.True -> Bool true
        | Tag.False -> Bool false
        | Tag.Table ->
            let t = v.Obj :?> LuaTable
            if (kindOf t).IsSome then fail path "a node cannot be an attribute value"
            let entries = t.Pairs() |> Seq.toList
            if entries |> List.forall (fun (k, _) -> k.Tag = Tag.Int) then
                List [ for i in 1L .. t.Length -> attrOf path (t.GetInt i) ]
            elif entries |> List.forall (fun (k, _) -> k.Tag = Tag.Str) then
                Map [ for k, value in entries -> k.Str, attrOf $"{path}.{k.Str}" value ]
            else fail path "a table attribute must be a list or a keyed map, not both"
        | _ -> fail path $"attribute cannot be a {Value.typeName v}"

    /// Array-part children, with nested plain arrays flattened and nil/false dropped.
    let rec private childrenOf path (t: LuaTable) : Child list =
        [ for i in 1L .. t.Length do
            let v = t.GetInt i
            match v.Tag with
            | Tag.Nil | Tag.False -> ()
            | Tag.Str -> yield Text v.Str
            | Tag.Int | Tag.Float -> yield Text (Numbers.toString v)
            | Tag.Table ->
                let child = v.Obj :?> LuaTable
                match kindOf child with
                | Some kind -> yield Nested (nodeOf $"{path}[{i}].{kind}" child)
                | None -> yield! childrenOf path child
            | _ -> fail path $"child {i} cannot be a {Value.typeName v}" ]

    and private nodeOf path (t: LuaTable) : Node =
        let kind = kindOf t |> Option.defaultWith (fun () -> fail path "table has no type; build it with a typeset builder")
        let attrs =
            [ for k, v in t.Pairs() do
                match k.Tag with
                | Tag.Int -> ()
                | Tag.Str when k.Str = "type" -> ()
                | Tag.Str -> yield k.Str, attrOf $"{path}.{k.Str}" v
                | _ -> fail path $"'{kind}' has a non-string key" ]
        Node.create kind attrs (childrenOf path t)

    /// Burn an evaluated builder tree into a markup node.
    let toNode (root: Value) : Node =
        if root.Tag <> Tag.Table then fail "script" $"expected a typeset tree, got {Value.typeName root}"
        let t = root.Obj :?> LuaTable
        nodeOf (kindOf t |> Option.defaultValue "root") t

    // ── Node -> Lua table ───────────────────────────────────────────────────

    let rec private attrValue (a: Attr) : Value =
        match a with
        | Num n when n = System.Math.Floor n && abs n < 9e15 -> Value.int (int64 n)
        | Num n -> Value.float n
        | Str s -> Value.str s
        | Bool b -> Value.ofBool b
        | List items ->
            let t = LuaTable()
            items |> List.iteri (fun i item -> t.Set(Value.int (int64 i + 1L), attrValue item))
            tableVal t
        | Map entries ->
            let t = LuaTable()
            for k, v in entries do t.Set(key k, attrValue v)
            tableVal t

    /// The builder-shaped table for a node, so Lua can inspect and edit a parsed document.
    let rec ofNode (node: Node) : Value =
        let t = LuaTable()
        t.Set(key "type", Value.str node.Kind)
        for k, v in node.Attrs do t.Set(key k, attrValue v)
        node.Children |> List.iteri (fun i child ->
            let v = match child with Text s -> Value.str s | Nested n -> ofNode n
            t.Set(Value.int (int64 i + 1L), v))
        tableVal t

    // ── installation ────────────────────────────────────────────────────────

    /// Surface markup errors as Lua errors so scripts can pcall them.
    let guard (f: unit -> 'a) : 'a =
        try f () with MarkupError (path, message) -> raise (LuaError(Value.str $"{path}: {message}"))

    /// Define the global `typeset` table on a Lua state and return it, so a host can add
    /// its own functions (render, save, ...).
    let install (state: Rbt.Lua.Lua) : LuaTable =
        let table = (state.DoString(prelude, "=typeset")).[0].Obj :?> LuaTable
        let interp = state.Interp
        table.Set(key "print", make interp "typeset.print" (lua { let! tree = value in return guard (fun () -> Sexp.print (toNode tree)) }))
        table.Set(key "parse", make interp "typeset.parse" (lua { let! text = str in return guard (fun () -> ofNode (Sexp.parse text)) }))
        state.SetGlobal("typeset", tableVal table)
        table

    /// Run a script with `typeset` installed and burn its result into a node. `setup` lets
    /// the host add its own globals (for example a template `module` loader) first.
    let evaluateWith (setup: Rbt.Lua.Lua -> unit) (script: string) : Node =
        let state = Rbt.Lua.Lua()
        install state |> ignore
        setup state
        let results = state.DoString(script, "=document")
        if results.Length = 0 then fail "script" "script must return typeset.doc{...}"
        toNode results.[0]

    /// Run a script with `typeset` installed and burn its result into a node.
    let evaluate (script: string) : Node = evaluateWith ignore script
