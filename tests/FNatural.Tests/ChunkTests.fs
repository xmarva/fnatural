module FNatural.Tests.ChunkTests

open System
open FNatural
open FNatural.Tests.Testing
open NUnit.Framework

/// One token per character makes limits exact.
let private exact size overlap =
    { MaxTokens = size
      Overlap = overlap
      Count = fun text -> text.Length * 1<token> }

[<Test>]
let ``chunks know their headings and never mix sections`` () =
    let text = "Intro.\n\n# Policy\n\n## Refunds\n\nWithin 30 days.\n\n## Delivery\n\nFree.\n\n# Contacts\n\nCall us."

    Chunk.split "policy.md" text
    |> List.map (fun c -> c.Headings, c.Text)
    |> equal
        [ [], "Intro."
          [ "Policy"; "Refunds" ], "# Policy\n\n## Refunds\n\nWithin 30 days."
          [ "Policy"; "Delivery" ], "## Delivery\n\nFree."
          [ "Contacts" ], "# Contacts\n\nCall us." ]

[<Test>]
let ``closing marks are not part of a heading, but F# is`` () =
    Chunk.split "" "## F#\n\nFun.\n\n## Notes ##\n\nMore."
    |> List.map _.Headings
    |> equal [ [ "F#" ]; [ "Notes" ] ]

[<Test>]
let ``code blocks stay whole and their comments are not headings`` () =
    let code = "```python\n# not a heading\n\nprint(1)\n```"

    Chunk.splitWith (exact 60<token> 0<token>) "" $"One sentence here. Another one there.\n\n{code}\n\nAfter."
    |> List.map _.Text
    |> equal [ "One sentence here. Another one there."; $"{code}\n\nAfter." ]

[<Test>]
let ``breaks fall between paragraphs when possible`` () =
    Chunk.splitWith (exact 30<token> 0<token>) "" "Aaaa aaaa aaaa aaaa.\n\nBbbb. Cccc cccc cccc."
    |> List.map _.Text
    |> equal [ "Aaaa aaaa aaaa aaaa."; "Bbbb. Cccc cccc cccc." ]

[<Test>]
let ``overlap repeats whole sentences`` () =
    Chunk.splitWith (exact 20<token> 8<token>) "" "Aa aa aa. Bb bb. Cc cc cc. Dd."
    |> List.map _.Text
    |> equal [ "Aa aa aa. Bb bb."; "Bb bb. Cc cc cc. Dd." ]

[<Test>]
let ``chunks are exact, fit the limit and cover the document`` () =
    for size, overlap in [ 12<token>, 0<token>; 40<token>, 15<token>; 200<token>, 50<token> ] do
        forAllDocuments (fun text ->
            let chunks = Chunk.splitWith (exact size overlap) "doc" text
            let covered = Array.zeroCreate<bool> text.Length

            for c in chunks do
                Array.fill covered c.Start c.Text.Length true

            chunks |> List.forall (fun c ->
                text.Substring(c.Start, c.Text.Length) = c.Text
                && c.Tokens <= size
                && c.Tokens = c.Text.Length * 1<token>
                && c.Text.Trim() <> "")
            && Seq.forall2 (fun isCovered c -> isCovered || Char.IsWhiteSpace c) covered text
            && chunks |> List.pairwise |> List.forall (fun (a, b) -> a.Start < b.Start))

[<Test>]
let ``long documents are processed quickly`` () =
    let text = String.replicate 20_000 "Короткое предложение номер один. "
    let watch = Diagnostics.Stopwatch.StartNew()
    let chunks = Chunk.split "" text
    isTrue "split" (chunks.Length > 100)
    isTrue $"took {watch.Elapsed}" (watch.Elapsed < TimeSpan.FromSeconds 5.0)

[<Test>]
let ``senseless options are rejected`` () =
    for options in [ exact 0<token> 0<token>; exact 10<token> 10<token>; exact 10<token> -1<token> ] do
        throws<ArgumentException> (fun () -> Chunk.splitWith options "" "text" |> ignore) |> ignore

[<Test>]
let ``pack respects order and budget and skips repetitions`` () =
    let chunk text =
        { Source = ""; Headings = []; Text = text; Start = 0; Tokens = Tokens.estimate text }

    let first = chunk "Refunds are accepted within thirty days"
    let repeated = chunk "Within thirty days refunds are accepted."
    let large = chunk (String.replicate 100 "unrelated filler words ")
    let small = chunk "Delivery is free"

    Chunk.pack 20<token> [ first; repeated; large; small ] |> equal [ first; small ]
