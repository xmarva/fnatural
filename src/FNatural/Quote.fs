namespace FNatural

open System
open System.Text.RegularExpressions

/// One difference between a quote and its source. Empty text means words were added or left out.
type Change = { Source: string; Quote: string }

type Verdict =
    /// The source says exactly this; case, punctuation and formatting aside.
    | Verbatim of Slice
    /// The source says something close. The changes show what was altered: `15` -> `51`, `not` -> ``.
    | Altered of Slice * Change list
    /// The source says nothing of the kind.
    | Missing

/// Checks that a quote given by a model really is in the source.
[<RequireQualifiedAccess>]
module Quote =

    // Unlike words for search, these keep what changes the meaning of a number: sign, percent, currency.
    let private token =
        Regex(
            @"(?<![\p{L}\p{M}\p{N}])[-−](?:\d+(?:[.,]\d+)*|(?=\p{Sc}))|[\p{Sc}%‰]|\d+(?:[.,]\d+)*|[\p{L}\p{M}\p{N}]+(?:['’]\p{L}+)*",
            RegexOptions.Compiled ||| RegexOptions.CultureInvariant
        )

    let private tokenize (text: string) =
        let slices = [| for m in token.Matches text -> { Text = m.Value; Start = m.Index } |]

        let normalize (s: Slice) =
            s.Text.ToLowerInvariant().Replace('ё', 'е').Replace('’', '\'').Replace('−', '-')

        slices, Array.map normalize slices

    // Fewest edits win; among equals, the most matching tokens. One number holds both: an edit costs more
    // than all possible matches can give back.
    let private matchCost = -1
    let private editCost (quote: string[]) = quote.Length + 1
    let private replaceCost edit (a: string) b = if a = b then matchCost else edit

    /// Finds the span of source tokens closest to the quote: approximate substring search (Sellers).
    let private closest (source: string[]) (quote: string[]) =
        let n = source.Length
        let edit = editCost quote
        // cost[j]: the cheapest way to turn a span ending at j into the quote read so far; from[j]: its start.
        let mutable cost = Array.zeroCreate<int> (n + 1)
        let mutable from = Array.init (n + 1) id
        let mutable nextCost = Array.zeroCreate<int> (n + 1)
        let mutable nextFrom = Array.zeroCreate<int> (n + 1)

        for i in 1 .. quote.Length do
            nextCost[0] <- i * edit
            nextFrom[0] <- 0

            for j in 1..n do
                let replace = cost[j - 1] + replaceCost edit quote[i - 1] source[j - 1]
                let added = cost[j] + edit
                let omitted = nextCost[j - 1] + edit

                if replace <= added && replace <= omitted then
                    nextCost[j] <- replace
                    nextFrom[j] <- from[j - 1]
                elif added <= omitted then
                    nextCost[j] <- added
                    nextFrom[j] <- from[j]
                else
                    nextCost[j] <- omitted
                    nextFrom[j] <- nextFrom[j - 1]

            let spareCost, spareFrom = cost, from
            cost <- nextCost
            from <- nextFrom
            nextCost <- spareCost
            nextFrom <- spareFrom

        let until = Seq.minBy (fun j -> cost[j]) (seq { 0..n })
        let edits = (cost[until] + quote.Length) / edit
        struct (from[until], until, edits)

    /// Aligns two token lists and groups neighbouring edits into changes, as (source range, quote range).
    let private changes (source: string[]) (quote: string[]) =
        let n, m = source.Length, quote.Length
        let edit = editCost quote
        let cost = Array2D.zeroCreate<int> (n + 1) (m + 1)

        for i in 0..n do
            for j in 0..m do
                cost[i, j] <-
                    if i = 0 || j = 0 then
                        (i + j) * edit
                    else
                        let replace = cost[i - 1, j - 1] + replaceCost edit source[i - 1] quote[j - 1]
                        min replace (edit + min cost[i - 1, j] cost[i, j - 1])

        let rec walk i j opened found =
            let close () =
                match opened with
                | Some(i', j') -> struct (i, i', j, j') :: found
                | None -> found

            if i > 0 && j > 0 && source[i - 1] = quote[j - 1] && cost[i, j] = cost[i - 1, j - 1] + matchCost then
                walk (i - 1) (j - 1) None (close ())
            elif i = 0 && j = 0 then
                close ()
            else
                let opened = Some(defaultArg opened (i, j))

                if i > 0 && j > 0 && cost[i, j] = cost[i - 1, j - 1] + edit then
                    walk (i - 1) (j - 1) opened found
                elif i > 0 && cost[i, j] = cost[i - 1, j] + edit then
                    walk (i - 1) j opened found
                else
                    walk i (j - 1) opened found

        walk n m None []

    /// Looks the quote up in the source. A quote with more than a third of its words changed counts as missing.
    let check (source: string) (quote: string) : Verdict =
        let sourceSlices, sourceTokens = tokenize source
        let quoteSlices, quoteTokens = tokenize quote

        if sourceTokens.Length = 0 || quoteTokens.Length = 0 then
            Missing
        else
            let struct (from, until, edits) = closest sourceTokens quoteTokens

            if until <= from || edits * 3 > quoteTokens.Length then
                Missing
            else
                let textBetween (text: string) (slices: Slice[]) a b =
                    if a = b then "" else text.Substring(slices[a].Start, slices[b - 1].End - slices[a].Start)

                let place =
                    { Text = textBetween source sourceSlices from until
                      Start = sourceSlices[from].Start }

                if edits = 0 then
                    Verbatim place
                else
                    Altered(
                        place,
                        [ for struct (a, b, c, d) in changes sourceTokens[from .. until - 1] quoteTokens do
                              { Source = textBetween source sourceSlices (from + a) (from + b)
                                Quote = textBetween quote quoteSlices c d } ]
                    )
