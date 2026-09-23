module Program

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Rbt.Typeset.Lua
open Rbt.Typeset.Markup

let private assertTrue message condition =
    if not condition then failwith message

let private labelsScript =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "labels.lua"))

let private render (node: Node) = Convert.render Convert.defaultOptions node
/// Templates are plain Lua modules; tests load them through a `module(name)` global,
/// the same shape the RedBat REPL provides.
let private templatesDir =
    let rec up (dir: DirectoryInfo) =
        if isNull dir then failwith "templates directory not found"
        elif Directory.Exists(Path.Combine(dir.FullName, "templates")) then Path.Combine(dir.FullName, "templates")
        else up dir.Parent
    up (DirectoryInfo AppContext.BaseDirectory)

let private withModules (state: Rbt.Lua.Lua) =
    let cache = Collections.Generic.Dictionary<string, Rbt.Lua.Value>()
    state.SetGlobal(
        "module",
        Rbt.Lua.Host.make state.Interp "module" (Rbt.Lua.Host.lua {
            let! name = Rbt.Lua.Host.str
            match cache.TryGetValue name with
            | true, loaded -> return loaded
            | _ ->
                let source = File.ReadAllText(Path.Combine(templatesDir, name + ".lua"))
                let loaded = state.DoString(source, "=" + name).[0]
                cache[name] <- loaded
                return loaded }))

let private evaluate (script: string) = TypesetLua.evaluateWith withModules script
let private run (script: string) = render (evaluate script)

let private withOutline (outline: bool) (script: string) =
    (if outline then "OUTLINE = true\n" else "OUTLINE = false\n") + script

let private tool (name: string) (args: string) =
    let startInfo = ProcessStartInfo(name, args)
    startInfo.RedirectStandardOutput <- true
    startInfo.RedirectStandardError <- true
    startInfo.UseShellExecute <- false
    use proc = Process.Start startInfo
    let output = proc.StandardOutput.ReadToEnd()
    proc.WaitForExit()
    if proc.ExitCode <> 0 then failwith $"{name} failed: {proc.StandardError.ReadToEnd()}"
    output

let private withPdf (pdf: byte[]) (f: string -> 'a) =
    let path = Path.Combine(Path.GetTempPath(), $"typeset-lua-{Guid.NewGuid():N}.pdf")
    try
        File.WriteAllBytes(path, pdf)
        f path
    finally
        File.Delete path

/// Word boxes from `pdftotext -bbox`, in points from the page's top-left.
let private words (pdf: byte[]) =
    withPdf pdf (fun path ->
        let html = tool "pdftotext" $"-bbox \"{path}\" -"
        Regex.Matches(html, "<word xMin=\"([\\d.]+)\" yMin=\"([\\d.]+)\" xMax=\"([\\d.]+)\" yMax=\"([\\d.]+)\">([^<]*)</word>")
        |> Seq.map (fun m ->
            let f (i: int) = Double.Parse(m.Groups.[i].Value, Globalization.CultureInfo.InvariantCulture)
            Net.WebUtility.HtmlDecode m.Groups.[5].Value, (f 1, f 2, f 3, f 4))
        |> Seq.toList)

let private wordBox (pdf: byte[]) (word: string) =
    words pdf
    |> List.tryFind (fun (w, _) -> w = word)
    |> Option.map snd
    |> Option.defaultWith (fun () -> failwith $"word '{word}' not found in PDF")

// Avery 5160 geometry, in points.
let private labelRect index =
    let col, row = index % 3, index / 3
    let x = 13.5 + float col * 198.0
    let y = 36.0 + float row * 72.0
    x, y, x + 189.0, y + 72.0

let private assertInside (label: int) (word: string) (x0, y0, x1, y1) =
    let lx0, ly0, lx1, ly1 = labelRect label
    assertTrue
        $"'{word}' at ({x0:F1},{y0:F1})-({x1:F1},{y1:F1}) is outside label {label} ({lx0},{ly0})-({lx1},{ly1})"
        (x0 >= lx0 && x1 <= lx1 && y0 >= ly0 && y1 <= ly1)

let private tests : (string * (unit -> unit)) list = [
    "labels render one sheet with every address", fun () ->
        let result = run (withOutline false labelsScript)
        assertTrue $"expected 1 page, got {result.PageCount}" (result.PageCount = 1)
        let text = words result.Pdf |> List.map fst |> String.concat " "
        for expected in [ "SCOTT"; "Constable"; "Ste"; "Meadows"; "89104" ] do
            assertTrue $"missing '{expected}' in: {text}" (text.Contains expected)

    "labels land inside their Avery cells", fun () ->
        let pdf = (run (withOutline false labelsScript)).Pdf
        assertInside 0 "SCOTT" (wordBox pdf "SCOTT")
        assertInside 0 "89129" (wordBox pdf "89129")
        assertInside 1 "Township" (wordBox pdf "Township")
        assertInside 1 "89101" (wordBox pdf "89101")
        assertInside 2 "Meadows" (wordBox pdf "Meadows")

    "label text is vertically centered", fun () ->
        let pdf = (run (withOutline false labelsScript)).Pdf
        // Label 1 has 4 lines; its block should sit mid-cell, not at the top or bottom.
        let lx0, ly0, lx1, ly1 = labelRect 1
        let inLabel = words pdf |> List.filter (fun (_, (x0, y0, _, _)) -> x0 >= lx0 && x0 <= lx1 && y0 >= ly0 && y0 <= ly1)
        let top = inLabel |> List.map (fun (_, (_, y0, _, _)) -> y0) |> List.min
        let bottom = inLabel |> List.map (fun (_, (_, _, _, y1)) -> y1) |> List.max
        let slack = abs ((top - ly0) - (ly1 - bottom))
        assertTrue $"label 1 is off-center: {top - ly0:F1}pt above vs {ly1 - bottom:F1}pt below" (slack < 6.0)

    "skip and copies fill later positions and spill to a second sheet", fun () ->
        let script = """
            local T = typeset
            return module("labels").sheet { stock = "5160", skip = 29, copies = 2, items = { "Solo Name\n1 Main St" } }
        """
        let result = run script
        assertTrue $"expected 2 pages, got {result.PageCount}" (result.PageCount = 2)
        assertInside 29 "Solo" (wordBox result.Pdf "Solo")

    "outline sheet draws all positions", fun () ->
        let result = run (withOutline true labelsScript)
        assertTrue "outline sheet should still be one page" (result.PageCount = 1)

    "unknown stock lists known stocks", fun () ->
        try
            run """return module("labels").sheet { stock = "Avery 9999", items = {} }""" |> ignore
            failwith "expected failure"
        with ex ->
            assertTrue $"unexpected message: {ex.Message}" (ex.Message.Contains "unknown label stock" && ex.Message.Contains "avery48860")

    "misspelled field reports its path", fun () ->
        try
            run """local T = typeset return T.doc { T.p "ok", T.place { x = 0, y = 0, w = 10, h = 10, algn = "left" } }""" |> ignore
            failwith "expected failure"
        with
        | MarkupError (path, message) ->
            assertTrue $"unexpected path {path}" (path = "doc[2].place")
            assertTrue $"unexpected message {message}" (message.Contains "algn")

    "sexp round-trips and renders the same layout", fun () ->
        let node = evaluate (withOutline true labelsScript)
        let text = Sexp.print node
        let reparsed = Sexp.parse text
        assertTrue "parse(print(node)) should equal node" (reparsed = node)
        assertTrue "print should be stable" (Sexp.print reparsed = text)
        assertTrue "labels sexp should contain placed labels" (text.Contains "(place :x 13.5 :y 36 :w 189 :h 72")
        assertTrue "layouts differ between script and sexp" (words (render node).Pdf = words (render reparsed).Pdf)

    "hand-written sexp renders", fun () ->
        let doc = """
            ; a hand-written .tyset document
            (doc :title "Memo" :page (:size letter :margin "1in") :size 11
              (h1 "Memo")
              (p "Quoted \"text\", " (span :bold true "bold") " and " (span :italic true "italic") ".")
              (box :border "0.5pt #999" :pad 6 (p "Boxed")))
        """
        let result = render (Sexp.parse doc)
        let text = words result.Pdf |> List.map fst |> String.concat " "
        for expected in [ "Memo"; "\"text\","; "bold"; "italic."; "Boxed" ] do
            assertTrue $"missing '{expected}' in: {text}" (text.Contains expected)

    "sexp syntax errors report a line", fun () ->
        try
            Sexp.parse "(doc\n  (p \"ok\")\n  (p oops))" |> ignore
            failwith "expected failure"
        with MarkupError (path, message) ->
            assertTrue $"unexpected location {path}: {message}" (path = "line 3" && message.Contains "oops")

    "lua can parse, edit, and print a stored document", fun () ->
        let stored = Sexp.print (evaluate "return typeset.doc { typeset.p 'first' }")
        let script = $"""
            local T = typeset
            local doc = T.parse [[{stored}]]
            doc[#doc + 1] = T.p {{ T.b "second" }}
            doc.title = "Edited"
            return doc
        """
        let edited = evaluate script
        let text = Sexp.print edited
        assertTrue $"unexpected edit result: {text}" (text = "(doc :title Edited (p \"first\") (p (span :bold true \"second\")))\n")
        let printed = evaluate $"return typeset.parse(typeset.print(typeset.parse [[{text}]]))"
        assertTrue "print/parse inside Lua should round-trip" (printed = edited)

    "general document builders render", fun () ->
        let script = """
            local T = typeset
            return T.doc {
              title = "Smoke", page = { size = "letter", margin = "1in" }, font = "Inter", size = 11,
              T.h1 "Quarterly Report",
              T.p { "Revenue grew ", T.b "18%", " driven by ", T.i "renewals", " and ", T.bi "upsell", "." },
              T.hr {},
              T.box { border = "0.5pt #999", pad = 8, bg = "#f3f4f6", T.p "Figures are unaudited." },
              T.pagebreak(),
              T.p { align = "center", "Page two" },
            }
        """
        let result = run script
        assertTrue $"expected 2 pages, got {result.PageCount}" (result.PageCount = 2)
        let text = words result.Pdf |> List.map fst |> String.concat " "
        for expected in [ "Quarterly"; "18%"; "renewals"; "upsell."; "unaudited."; "two" ] do
            assertTrue $"missing '{expected}' in: {text}" (text.Contains expected)
]

[<EntryPoint>]
let main argv =
    // `-- <dir>` writes the sample sheets (PDF + PNG) for visual inspection.
    match argv with
    | [| "--samples"; dir |] ->
        Directory.CreateDirectory dir |> ignore
        for name, outline in [ "labels-48860", false; "labels-48860-outline", true ] do
            let pdfPath = Path.Combine(dir, name + ".pdf")
            let node = evaluate (withOutline outline labelsScript)
            File.WriteAllText(Path.Combine(dir, name + ".tyset"), Sexp.print node)
            File.WriteAllBytes(pdfPath, (render node).Pdf)
            tool "pdftoppm" $"-png -r 100 -singlefile \"{pdfPath}\" \"{Path.Combine(dir, name)}\"" |> ignore
            printfn "wrote %s" pdfPath
        0
    | _ ->
        let mutable failures = 0
        for name, test in tests do
            try
                test ()
                printfn "PASS %s" name
            with ex ->
                failures <- failures + 1
                printfn "FAIL %s\n     %s" name ex.Message
        if failures = 0 then 0 else 1
