/// Liang's hyphenation algorithm implementation
namespace Rbt.Typeset.Hyphenation

open System.Collections.Generic

/// Hyphenation patterns storage
type HyphenationPatterns = {
    /// Pattern -> scores array (e.g., "tion" -> [|0;0;1;0;0|])
    Patterns: Dictionary<string, int[]>
    /// Minimum characters before first hyphen
    LeftMin: int
    /// Minimum characters after last hyphen
    RightMin: int
}

module HyphenationPatterns =
    /// Parse a TeX-style pattern like "a1bc2d" into ("abcd", [|0;1;0;2;0|])
    let parsePattern (pattern: string) : string * int[] =
        let chars = ResizeArray<char>()
        let scores = ResizeArray<int>()
        let mutable lastWasDigit = false

        for c in pattern do
            if System.Char.IsDigit c then
                scores.Add(int c - int '0')
                lastWasDigit <- true
            else
                if not lastWasDigit then
                    scores.Add(0)
                chars.Add(System.Char.ToLowerInvariant c)
                lastWasDigit <- false

        if not lastWasDigit then
            scores.Add(0)

        System.String(chars.ToArray()), scores.ToArray()

    /// Create patterns from a list of TeX-style pattern strings
    let fromPatternList (leftMin: int) (rightMin: int) (patterns: string list) : HyphenationPatterns =
        let dict = Dictionary<string, int[]>()
        for p in patterns do
            let key, scores = parsePattern p
            dict.[key] <- scores
        { Patterns = dict; LeftMin = leftMin; RightMin = rightMin }

    /// Empty patterns (no hyphenation)
    let empty = { Patterns = Dictionary(); LeftMin = 2; RightMin = 2 }

/// Liang's hyphenation algorithm
module Liang =
    /// Find hyphenation points in a word
    let hyphenate (patterns: HyphenationPatterns) (word: string) : int list =
        if word.Length < patterns.LeftMin + patterns.RightMin then
            []
        else
            let word = word.ToLowerInvariant()
            let paddedWord = "." + word + "."
            let n = paddedWord.Length
            let scores = Array.zeroCreate (n + 1)

            // Find all matching patterns
            for i in 0 .. n - 1 do
                for len in 1 .. n - i do
                    let substr = paddedWord.Substring(i, len)
                    match patterns.Patterns.TryGetValue(substr) with
                    | true, patternScores ->
                        for j in 0 .. patternScores.Length - 1 do
                            let pos = i + j
                            if pos < scores.Length then
                                scores.[pos] <- max scores.[pos] patternScores.[j]
                    | false, _ -> ()

            // Odd scores = hyphenation point
            // Adjust for padding and min constraints
            [ for i in patterns.LeftMin + 1 .. word.Length - patterns.RightMin do
                if scores.[i + 1] % 2 = 1 then
                    yield i ]

/// Full US English hyphenation patterns (4938 patterns from TeX hyph-en-us)
module EnglishPatterns =
    /// Lazy-initialized patterns to avoid startup cost
    let private lazyPatterns = lazy (
        HyphenationPatterns.fromPatternList 2 3
            (EnglishPatternsData.patterns |> Array.toList)
    )

    /// Default English hyphenation patterns (full TeX hyph-en-us, ~4938 patterns)
    let defaults = lazyPatterns.Value

/// IHyphenator implementation using Liang's algorithm
type LiangHyphenator(patterns: HyphenationPatterns) =
    interface Rbt.Typeset.Breaking.IHyphenator with
        member _.Hyphenate word = Liang.hyphenate patterns word

module Hyphenator =
    /// Create an English hyphenator
    let english () : Rbt.Typeset.Breaking.IHyphenator =
        LiangHyphenator(EnglishPatterns.defaults) :> _

    /// Create a hyphenator from custom patterns
    let fromPatterns (patterns: HyphenationPatterns) : Rbt.Typeset.Breaking.IHyphenator =
        LiangHyphenator(patterns) :> _

    /// No hyphenation
    let none () : Rbt.Typeset.Breaking.IHyphenator =
        Rbt.Typeset.Breaking.NoHyphenation() :> _
