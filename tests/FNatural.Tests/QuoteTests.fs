module FNatural.Tests.QuoteTests

open System
open FNatural
open FNatural.Tests.Testing
open NUnit.Framework

let private source =
    "Отчёт за 2025 год.\n\nВыручка компании выросла на **15%** и достигла 120 млн рублей. Компания не планирует сокращать персонал."

[<Test>]
let ``formatting, case and punctuation do not matter`` () =
    match Quote.check source "выручка компании выросла на 15 % и достигла 120 млн рублей" with
    | Verbatim place ->
        place.Text |> equal "Выручка компании выросла на **15%** и достигла 120 млн рублей"
        source.Substring(place.Start, place.Text.Length) |> equal place.Text
    | other -> Assert.Fail $"%A{other}"

[<Test>]
let ``an altered number is shown`` () =
    match Quote.check source "Выручка компании выросла на 51% и достигла 120 млн рублей" with
    | Altered(_, changes) -> changes |> equal [ { Source = "15"; Quote = "51" } ]
    | other -> Assert.Fail $"%A{other}"

[<Test>]
let ``a dropped negation is shown`` () =
    match Quote.check source "Компания планирует сокращать персонал" with
    | Altered(_, changes) -> changes |> equal [ { Source = "не"; Quote = "" } ]
    | other -> Assert.Fail $"%A{other}"

[<Test>]
let ``sign and currency matter`` () =
    let changes source quote =
        match Quote.check source quote with
        | Altered(_, changes) -> changes
        | other -> failwith $"%A{other}"

    changes "Total growth was -5% last year" "Total growth was 5% last year" |> equal [ { Source = "-5"; Quote = "5" } ]
    changes "It costs $20 per month" "It costs €20 per month" |> equal [ { Source = "$"; Quote = "€" } ]

[<Test>]
let ``invented quotes are missing`` () =
    for quote in [ "Чистая прибыль упала вдвое"; ""; "..."; "компания" + String.replicate 50 " выдумка" ] do
        Quote.check source quote |> equal Missing

    Quote.check "" "anything" |> equal Missing

[<Test>]
let ``any part of a document is verbatim`` () =
    let random = Random 7

    forAllDocuments (fun text ->
        let words =
            [| for m in Text.RegularExpressions.Regex.Matches(text, @"\S*[\p{L}\d]\S*") ->
                   { Text = m.Value; Start = m.Index } |]

        words.Length = 0
        || (let a = random.Next words.Length
            let b = random.Next(a, words.Length)
            let quote = text.Substring(words[a].Start, words[b].End - words[a].Start)

            match Quote.check text quote with
            | Verbatim place -> text.Substring(place.Start, place.Text.Length) = place.Text
            | _ -> false))
