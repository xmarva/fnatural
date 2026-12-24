module FNatural.Tests.Testing

open FsCheck
open FsCheck.FSharp
open NUnit.Framework

/// Compares by F# structural equality and requires both sides to have the same type.
let equal (expected: 'a) (actual: 'a) =
    if actual <> expected then
        Assert.Fail $"Expected:\n%A{expected}\n\nActual:\n%A{actual}"

let isTrue (what: string) condition = Assert.That((condition: bool), what)

/// Runs the action, requires it to fail with the given exception and returns that exception.
let throws<'e when 'e :> exn> (action: unit -> unit) : 'e =
    try
        action ()
        failwith $"Expected {typeof<'e>.Name}, but nothing happened"
    with :? 'e as error ->
        error

/// Documents glued from fragments that are tricky for splitting, searching and hiding.
let private documents =
    let fragments =
        [ "# Title\n"; "## Раздел 2\n"; "### Deep\n"; "\n"; "\n\n"; "\r\n"; "```\n"; "```fsharp\n"; "~~~\n"; "    "; "\t"
          "- item\n"; "1. пункт\n"; "| a | b |\n"; "word "; "слово "; "Конец. "; "What?! "; "г. Москва "; "т.е. "
          "3.14 "; "e\u0301 "; "👩‍👩‍👧 "; "\uD83D"; "日本語。"; "a@b.ru "; "[EMAIL_1] "; "+7 (912) 345-67-89 "; "[1] "
          "4111 1111 1111 1111 "; "\u200B"; "\u00A0"; "don’t "; "-15% "; "$20 "; "«цитата» "; String.replicate 300 "x" ]

    Gen.elements fragments |> Gen.listOf |> Gen.map (String.concat "")

let forAllDocuments (property: string -> bool) =
    Check.One(Config.QuickThrowOnFailure.WithMaxTest 500, Prop.forAll (Arb.fromGen documents) property)

let run computation = Async.RunSynchronously(computation, timeout = 10_000)
