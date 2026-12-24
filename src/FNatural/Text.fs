namespace FNatural

open System
open System.Text
open System.Text.RegularExpressions

/// A fragment that remembers where it came from:
/// `source.Substring(slice.Start, slice.Text.Length) = slice.Text`.
[<Struct>]
type Slice =
    { Text: string
      Start: int }

    member slice.End = slice.Start + slice.Text.Length

/// Splitting and cleaning of raw text.
[<RequireQualifiedAccess>]
module Text =

    let private compiled pattern =
        Regex(pattern, RegexOptions.Compiled ||| RegexOptions.CultureInvariant)

    let private word = compiled @"[\p{L}\p{M}\p{N}]+(?:['’]\p{L}+)*"

    // Zero-width characters, soft hyphens, bidi overrides, Unicode "tag" characters, control codes.
    let private invisible =
        compiled @"[\u200B\u2060\uFEFF\u00AD\u202A-\u202E\u2066-\u2069\p{Cc}-[\n\t]]|\uDB40[\uDC00-\uDC7F]"

    let private loneSurrogate =
        compiled @"[\uD800-\uDBFF](?![\uDC00-\uDFFF])|(?<![\uD800-\uDBFF])[\uDC00-\uDFFF]"

    let private blanks = compiled @"[\p{Zs}\t]+"
    let private blankLines = compiled @" ?\n ?(?:\n ?)+"
    let private lineEdges = compiled @" ?\n ?"

    /// Normalizes text taken from PDFs, web pages and chats: composes Unicode (NFC), collapses
    /// whitespace, and removes invisible characters, which can hide instructions from a human
    /// reader but not from a model. Indentation is not preserved, so do not use it on code.
    let clean (text: string) =
        let text = text.Replace("\r\n", "\n").Replace('\r', '\n')
        let text = loneSurrogate.Replace(invisible.Replace(text, ""), "\uFFFD")
        let text = blanks.Replace(text.Normalize NormalizationForm.FormC, " ")
        let text = blankLines.Replace(text, "\n\n")
        lineEdges.Replace(text, "\n").Trim()

    /// Runs of letters and digits in any script. `don't` is one word, `state-of-the-art` is four.
    let words (text: string) : Slice[] =
        [| for m in word.Matches text -> { Text = m.Value; Start = m.Index } |]

    // Shortenings that do not end a sentence before a capital letter or a number...
    let private shortenings =
        Set [ "г"; "ул"; "см"; "им"; "проф"; "акад"; "обл"; "пр"; "пер"; "пл"; "св"; "тов"; "напр"; "ср"
              "т.е"; "т.к"; "т.н"; "mr"; "mrs"; "ms"; "dr"; "prof"; "st"; "vs"; "e.g"; "i.e"; "cf"
              "sen"; "gen"; "capt"; "lt" ]

    // ...and those that do not end it before a number.
    let private numbered =
        Set [ "д"; "стр"; "рис"; "табл"; "гл"; "ст"; "п"; "пп"; "кв"; "корп"; "тел"; "fig"; "no"; "vol"; "p"; "pp"; "ch" ]

    // Any run of terminators with its closing quotes; or a line break that starts a new block.
    let private boundary =
        compiled
            @"(?<![.!?…])[.!?…]+[\p{Pe}\p{Pf}""'*_]*(?=\s|$)|[。！？]+[\p{Pe}\p{Pf}]*|\n(?=[ \t]*(?:\n|[-*+•–—] |\d+[.)] |\#{1,6} |\|))"

    let private lastToken = Regex(@"[\p{L}\p{N}.]+$", RegexOptions.CultureInvariant ||| RegexOptions.RightToLeft)

    let private endsSentence (text: string) (m: Match) =
        if m.Value[0] = '\n' || "。！？".Contains m.Value[0] then
            true
        else
            let next =
                Seq.init (text.Length - m.Index - m.Length) (fun i -> text[m.Index + m.Length + i])
                |> Seq.tryFind (fun c -> not (Char.IsWhiteSpace c || Char.IsPunctuation c))

            match next with
            | Some c when Char.IsLower c -> false
            | _ when m.Value[0] <> '.' || m.Value.StartsWith ".." -> true
            | _ ->
                // The longest shortening is short, so a few characters back are enough.
                let from = max 0 (m.Index - 12)
                let before = text.Substring(from, m.Index - from)
                let token = lastToken.Match(before).Value.TrimStart '.'
                let lower = token.ToLowerInvariant()
                let isInitials = token <> "" && token.Split '.' |> Array.forall (fun s -> s.Length = 1 && Char.IsUpper s[0])
                let isYear = lower = "г" && Regex.IsMatch(before, @"\d\s*г$")

                let isListNumber =
                    token <> ""
                    && Seq.forall Char.IsDigit token
                    && (let line = text.LastIndexOf('\n', max 0 (m.Index - 1)) + 1
                        let start = m.Index - token.Length
                        start >= line && String.IsNullOrWhiteSpace(text.Substring(line, start - line)))

                let isShortening =
                    shortenings.Contains lower && not isYear
                    || numbered.Contains lower && Option.exists Char.IsDigit next

                not (isInitials || isListNumber || isShortening)

    /// Splits text into sentences. Knows initials, common English and Russian abbreviations, numbered
    /// lists and closing quotes; list items, headings and table rows are kept apart.
    let sentences (text: string) : Slice[] =
        let trimmed from until =
            let mutable a = from
            let mutable b = until

            while a < b && Char.IsWhiteSpace text[a] do
                a <- a + 1

            while b > a && Char.IsWhiteSpace text[b - 1] do
                b <- b - 1

            if a < b then
                Some { Text = text.Substring(a, b - a); Start = a }
            else
                None

        let cuts =
            [ 0
              for m in boundary.Matches text do
                  if endsSentence text m then
                      m.Index + m.Length
              text.Length ]

        cuts |> List.pairwise |> List.choose (fun (a, b) -> trimmed a b) |> List.toArray
