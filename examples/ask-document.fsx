// Answers a question about a Markdown or text file with Claude and checks every quote. From the repository root:
//   dotnet build src/FNatural -c Release
//   dotnet fsi examples/ask-document.fsx README.md "What does Quote.check return?"
// Credentials: `ant auth login` or ANTHROPIC_API_KEY. Any other IChatClient works the same way.
#r "nuget: Anthropic, 13.25.0"
#r "nuget: Microsoft.Extensions.AI.Abstractions, 11.1.0"
#r "../src/FNatural/bin/Release/net10.0/FNatural.dll"

open System.IO
open Anthropic
open Microsoft.Extensions.AI
open FNatural

let path, question =
    match fsi.CommandLineArgs with
    | [| _; path; question |] -> path, question
    | _ -> failwith "Usage: dotnet fsi examples/ask-document.fsx <file> <question>"

let llm =
    (new AnthropicClient()).AsIChatClient("claude-opus-5-6", 16000)
    |> Llm.ofChatClient
    |> Llm.hiding Redact.standard

let relevant =
    File.ReadAllText path
    |> Chunk.split path
    |> Search.index _.Titled
    |> Search.find 20 question
    |> List.map _.Item
    |> Chunk.pack 3000<token>

match llm |> Grounded.answer question relevant |> Async.RunSynchronously with
| Ok [] -> printfn "The document does not answer this."
| Ok statements ->
    for s in statements do
        match s.Verdict with
        | Verbatim place -> printfn $"{s.Text}\n  confirmed at {place.Start}: \"{place.Text}\"\n"
        | Altered(place, changes) -> printfn $"{s.Text}\n  the source differs: \"{place.Text}\" %A{changes}\n"
        | Missing -> printfn $"{s.Text}\n  NOT IN THE DOCUMENT: \"{s.Quote}\"\n"
| Error bad -> printfn $"Unusable reply: {bad.Errors}"
