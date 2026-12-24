# FNatural

**The deterministic half of an LLM app, in F#.**

A language model writes well, but it reads only what fits, sees everything you send, and sometimes quotes what
a document never said. FNatural does the work around the model: it prepares what goes in and checks what comes
out. Plain functions, no framework, any provider.

```text
document ─► chunk ─► search ─► pack into a token budget ─► hide personal data ─► LLM
                                                                                  │
   your F# types ◄─ quotes checked against the document ◄─ parsed and corrected ◄─┘
```

```fsharp
type Topic =
    | Billing
    | Bug of steps: string list
    | Other

let! topic = llm |> Llm.ask<Topic> $"What is this ticket about?\n{ticket}"
// Ok (Bug ["open settings"; "press save"])
```

The union becomes a JSON Schema, the reply becomes a value, and the compiler makes you handle every case.
`System.Text.Json` in .NET 10 throws on F# unions; here they are the point.

## Getting started

Needs .NET 10. The package is not on NuGet yet, so reference the project:

```bash
dotnet add reference path/to/fnatural/src/FNatural/FNatural.fsproj
```

A model is a function, `Request -> Async<string>`. Get one from any `IChatClient`
([Microsoft.Extensions.AI](https://learn.microsoft.com/dotnet/ai/microsoft-extensions-ai): Anthropic, OpenAI,
Azure, Ollama and others), and add behaviour by wrapping:

```fsharp
let llm = chatClient |> Llm.ofChatClient |> Llm.hiding Redact.standard
```

## Before the model

**Chunk, search, pack.** Chunks follow Markdown sections, keep their headings and know their exact position.
Search is BM25 with real English and Russian stemming, in the same text if need be. Budgets are measured in
`int<token>`, so characters cannot be passed by mistake.

```fsharp
let relevant =
    Chunk.split "policy.md" policy
    |> Search.index _.Titled
    |> Search.find 20 "how do I get a refund"
    |> List.map _.Item
    |> Chunk.pack 3000<token>
```

Have embeddings? Rank by them with `Search.nearest` and merge both rankings with `Search.fuse`.

**Hide personal data, reversibly.** Emails, phones, cards, IBANs, IPs, API keys, Russian INN, SNILS and
passports; checksums keep false alarms down.

```fsharp
let safe = Redact.hide Redact.standard "Call +7 912 345-67-89 or write to ann@example.com"
// safe.Text = "Call [PHONE_1] or write to [EMAIL_1]"
Redact.reveal safe.Secrets "Sent to [EMAIL_1]" // "Sent to ann@example.com"
```

**Do not call the model at all.** Rules and a small classifier take the easy majority for free.

```fsharp
let route text =
    match text with
    | Mentions "cancel subscription" -> Sure Cancel // any form and order: "subscriptions cancelled"
    | text -> Classifier.decide 0.9 classifier text // Sure label, or Unsure candidates: ask the model
```

`Classifier.cutoff 0.95 examples` finds the confidence that keeps 95% accuracy on your own examples.

## After the model

**Typed replies.** Records, unions, options, lists, maps, dates and units of measure. If a reply does not fit,
the model is shown the exact errors, such as `$.items[2].price: expected a number, got "12 USD"`, and tries again.

**Checked quotes.** `Quote.check` finds a quote in its source and shows what was changed on the way:

```fsharp
match Quote.check report "Revenue grew by 51% in 2025" with
| Verbatim place -> $"confirmed at {place.Start}"
| Altered(_, changes) -> $"the source differs: {changes}" // [{ Source = "15"; Quote = "51" }]
| Missing -> "made up"
```

**Both together.** `Grounded.answer` answers from your documents, one statement at a time, each with a verdict:

```fsharp
let! answer = llm |> Grounded.answer "How long does a refund take?" relevant
```

A verbatim quote proves that the source says so, not that the conclusion drawn from it is right.

## Everything in it

| Module | What it does |
| --- | --- |
| `Text` | Words and sentences with positions; `clean` also strips characters invisible to people but not to models |
| `Terms` | Stems, stop words, `Mentions` pattern, term overlap |
| `Tokens` | `int<token>` and an estimate without vocabulary files |
| `Chunk` | Markdown-aware splitting, packing into a budget |
| `Search` | BM25, cosine similarity, rank fusion |
| `Classifier` | Naive Bayes that can say "not sure" |
| `Redact` | Hiding and restoring personal data |
| `Quote` | Verdicts on quotes |
| `Json` | F# type to JSON Schema, reply to F# value |
| `Llm` | `ask`, correction, wrappers, adapter for `IChatClient` |
| `Grounded` | Answers with checked quotes |

[llms.txt](llms.txt) is a one-page reference to give to a coding agent. Runnable examples:
[offline.fsx](examples/offline.fsx) needs no model, [ask-document.fsx](examples/ask-document.fsx) uses Claude.

## Limits

- Stemming and stop words cover English and Russian. Other Latin and Cyrillic languages go through the same
  stemmers and get rougher results; text without spaces, such as Chinese, is not segmented.
- `Tokens.estimate` stayed within about 10% of OpenAI's `o200k_base` on English and Russian Wikipedia articles, but was
  26% low on a Ukrainian one, and every model counts differently. For hard limits pass your own `TokenCounter`.
- Redaction finds what has a recognizable form. Names and street addresses do not.
- The search index and the classifier live in memory and are rebuilt at start.
- Recursive types are rejected, because providers reject recursive schemas.

## Development

```bash
dotnet test
```

The stemmers reproduce the [Snowball](https://snowballstem.org) reference vocabularies; the tests replay a sample.

## License

[MIT](LICENSE). The stemmers follow the Snowball algorithms, which are under
[BSD-3-Clause](THIRD-PARTY-NOTICES.txt).
