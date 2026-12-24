namespace FNatural

open System
open System.Globalization
open System.Text.RegularExpressions

/// A piece of a document, small enough to search and to put into a prompt.
type Chunk =
    { /// Whatever identifies the document: a path, a URL, a title.
      Source: string
      /// Headings above the chunk, outermost first.
      Headings: string list
      /// An exact piece of the document, found at `Start`.
      Text: string
      Start: int
      Tokens: int<token> }

    /// The text preceded by its headings: what to index and embed, since a paragraph
    /// often makes sense only under its heading.
    member chunk.Titled =
        if chunk.Headings.IsEmpty then
            chunk.Text
        else
            String.concat " › " chunk.Headings + "\n\n" + chunk.Text

type ChunkOptions =
    { MaxTokens: int<token>
      /// How much of the previous chunk to repeat, in whole sentences.
      Overlap: int<token>
      Count: TokenCounter }

[<RequireQualifiedAccess>]
module Chunk =

    let defaults =
        { MaxTokens = 400<token>
          Overlap = 50<token>
          Count = Tokens.estimate }

    let private heading = Regex(@"^ {0,3}(#{1,6})[ \t]+(\S.*)$", RegexOptions.CultureInvariant)
    let private fence = Regex(@"^ {0,3}(`{3,}|~{3,})(.*)$", RegexOptions.CultureInvariant)

    /// Drops the optional closing marks of `## Title ##`, but not the last character of `## F#`.
    let private title (text: string) =
        let bare = text.TrimEnd '#'
        if bare = "" || Char.IsWhiteSpace bare[bare.Length - 1] then bare.TrimEnd() else text

    /// The smallest unit packing works with: a sentence, a list item, a code block. Never exceeds the limit.
    [<Struct>]
    type private Atom =
        { From: int
          To: int
          EndsBlock: bool }

    type private Block =
        | Heading of level: int * text: string
        | Prose
        | Code

    /// Markdown structure as (kind, from, to). Plain text simply comes out as paragraphs.
    let private blocks (source: string) =
        let found = ResizeArray<struct (Block * int * int)>()
        let mutable start = 0
        let mutable prose = ValueNone
        let mutable code = ValueNone

        let endProse until =
            match prose with
            | ValueSome from -> found.Add(struct (Prose, from, until))
            | ValueNone -> ()

            prose <- ValueNone

        let mutable until = 0

        for raw in source.Split '\n' do
            let line = raw.TrimEnd()
            let at = start
            start <- start + raw.Length + 1

            match code with
            | ValueSome struct (from, closing: string) ->
                let mark = line.Trim()

                if mark.StartsWith(closing, StringComparison.Ordinal) && mark.Trim closing[0] = "" then
                    found.Add(struct (Code, from, at + line.Length))
                    code <- ValueNone
            | ValueNone ->
                let isFence = fence.Match line
                let isHeading = heading.Match line

                if isFence.Success then
                    endProse until
                    code <- ValueSome(struct (at, isFence.Groups[1].Value))
                elif isHeading.Success then
                    endProse until
                    let kind = Heading(isHeading.Groups[1].Length, title isHeading.Groups[2].Value)
                    found.Add(struct (kind, at, at + line.Length))
                elif line = "" then
                    endProse until
                elif prose.IsNone then
                    prose <- ValueSome at

            if line <> "" then
                until <- at + line.Length

        match code with
        | ValueSome struct (from, _) -> found.Add(struct (Code, from, until))
        | ValueNone -> endProse until

        found

    /// Splits [from, until) so that every piece fits, at whitespace when possible and never inside a character.
    let private cutToFit fits (source: string) from until =
        let insideCharacter i =
            i < until
            && (Char.IsLowSurrogate source[i]
                || match Char.GetUnicodeCategory source[i] with
                   | UnicodeCategory.NonSpacingMark
                   | UnicodeCategory.SpacingCombiningMark
                   | UnicodeCategory.EnclosingMark -> true
                   | _ -> false)

        let pieceEnd from =
            // Invariant of the binary search: [from, low) fits, [from, high) does not.
            let mutable low = from
            let mutable high = until

            while high - low > 1 do
                let middle = low + (high - low) / 2
                if fits from middle then low <- middle else high <- middle

            let space =
                seq { low .. -1 .. from + (low - from) / 2 + 1 }
                |> Seq.tryFind (fun i -> Char.IsWhiteSpace source[i])

            let mutable stop = defaultArg space low

            while stop > from && insideCharacter stop do
                stop <- stop - 1

            if stop = from then
                // Not even one character fits: take it anyway, or we would never finish.
                stop <- from + 1

                while insideCharacter stop do
                    stop <- stop + 1

            stop

        let pieces = ResizeArray<struct (int * int)>()
        let mutable at = from

        while at < until do
            if Char.IsWhiteSpace source[at] then
                at <- at + 1
            else
                let stop = if fits at until then until else pieceEnd at
                let length = source.Substring(at, stop - at).TrimEnd().Length
                pieces.Add(struct (at, at + length))
                at <- stop

        pieces

    let private atoms fits (source: string) kind from until =
        let units =
            match kind with
            | Code when not (fits from until) ->
                let mutable at = from

                [ for line in source.Substring(from, until - from).Split '\n' do
                      let start = at
                      at <- at + line.Length + 1

                      if line.Trim() <> "" then
                          struct (start, start + line.TrimEnd().Length) ]
            | Prose ->
                [ for s in Text.sentences (source.Substring(from, until - from)) do
                      struct (from + s.Start, from + s.End) ]
            | _ -> [ struct (from, until) ]

        let pieces =
            [| for struct (a, b) in units do
                   if fits a b then struct (a, b) else yield! cutToFit fits source a b |]

        pieces
        |> Array.mapi (fun i (struct (a, b)) ->
            { From = a
              To = b
              EndsBlock = (i = pieces.Length - 1) })

    /// Sections begin at headings. A heading directly under its parent stays in the parent's section.
    let private sections fits (source: string) =
        let found = ResizeArray<struct (string list * Atom[])>()
        let current = ResizeArray<Atom>()
        let mutable path: (int * string) list = []
        let mutable hasBody = false

        let endSection () =
            if current.Count > 0 then
                found.Add(struct (List.map snd path, current.ToArray()))

            current.Clear()
            hasBody <- false

        for struct (kind, from, until) in blocks source do
            match kind with
            | Heading(level, text) ->
                let isChild =
                    match List.tryLast path with
                    | Some(parent, _) -> level > parent
                    | None -> true

                if hasBody || not isChild then
                    endSection ()

                path <- (path |> List.filter (fun (l, _) -> l < level)) @ [ level, text ]
            | Prose
            | Code -> hasBody <- true

            current.AddRange(atoms fits source kind from until)

        endSection ()
        found

    /// Splits a Markdown or plain-text document. Every chunk is an exact piece of the document, fits into
    /// `MaxTokens`, stays within one section, and breaks between paragraphs or sentences when it can.
    let splitWith (options: ChunkOptions) (source: string) (text: string) : Chunk list =
        if options.MaxTokens <= 0<token> then
            invalidArg (nameof options) "MaxTokens must be positive."

        if options.Overlap < 0<token> || options.Overlap >= options.MaxTokens then
            invalidArg (nameof options) "Overlap must be at least zero and less than MaxTokens."

        let count from until = options.Count(text.Substring(from, until - from))
        let fits from until = count from until <= options.MaxTokens

        [ for struct (path, atoms) in sections fits text do
              // `start` is the first atom of the chunk, `fresh` the first one no chunk has covered yet.
              let mutable start = 0
              let mutable fresh = 0

              while fresh < atoms.Length do
                  let from = atoms[start].From
                  let mutable last = fresh

                  while last + 1 < atoms.Length && fits from atoms[last + 1].To do
                      last <- last + 1

                  if last + 1 < atoms.Length && not atoms[last].EndsBlock then
                      let paragraphEnd =
                          seq { last - 1 .. -1 .. fresh }
                          |> Seq.takeWhile (fun i -> 2 * count from atoms[i].To >= options.MaxTokens)
                          |> Seq.tryFind (fun i -> atoms[i].EndsBlock)

                      last <- defaultArg paragraphEnd last

                  { Source = source
                    Headings = path
                    Text = text.Substring(from, atoms[last].To - from)
                    Start = from
                    Tokens = count from atoms[last].To }

                  let next = last + 1
                  let mutable again = next

                  if next < atoms.Length then
                      while again - 1 > start
                            && count atoms[again - 1].From atoms[last].To <= options.Overlap
                            && fits atoms[again - 1].From atoms[next].To do
                          again <- again - 1

                  start <- again
                  fresh <- next ]

    let split source text = splitWith defaults source text

    /// Takes chunks in the given order, best first, while they fit into the budget.
    /// Skips the ones that mostly repeat what is already taken.
    let pack (budget: int<token>) (chunks: Chunk seq) : Chunk list =
        let folder (taken, left) chunk =
            if chunk.Tokens <= left && taken |> List.forall (fun c -> Terms.overlap c.Text chunk.Text < 0.8) then
                chunk :: taken, left - chunk.Tokens
            else
                taken, left

        chunks |> Seq.fold folder ([], budget) |> fst |> List.rev
