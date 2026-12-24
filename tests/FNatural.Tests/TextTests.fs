module FNatural.Tests.TextTests

open System
open System.IO
open FNatural
open FNatural.Tests.Testing
open NUnit.Framework

let private sentences text = Text.sentences text |> Array.map _.Text |> Array.toList
let private words text = Text.words text |> Array.map _.Text |> Array.toList

[<Test>]
let ``words are found in any script`` () =
    words "Привет, мир! It's a state-of-the-art тест, 日本語 №123."
    |> equal [ "Привет"; "мир"; "It's"; "a"; "state"; "of"; "the"; "art"; "тест"; "日本語"; "123" ]

[<Test>]
let ``sentences survive abbreviations, initials and numbers`` () =
    sentences "А. С. Пушкин родился в г. Москва, на ул. Немецкой. Это рис. 5. Dr. Smith paid $3.50, i.e. a lot. Really?! Yes."
    |> equal
        [ "А. С. Пушкин родился в г. Москва, на ул. Немецкой."
          "Это рис. 5."
          "Dr. Smith paid $3.50, i.e. a lot."
          "Really?!"
          "Yes." ]

[<Test>]
let ``a shortening can still end a sentence`` () =
    sentences "Основана в 2020 г. Компания растёт. Хлеб, молоко и т. д. Потом чай. The U.S. Army left."
    |> equal [ "Основана в 2020 г."; "Компания растёт."; "Хлеб, молоко и т. д."; "Потом чай."; "The U.S. Army left." ]

[<Test>]
let ``quotes stay with their sentence and dialogue is not broken`` () =
    sentences "«Куда ты?» спросил он. Она ответила: «Домой.» Дверь закрылась…"
    |> equal [ "«Куда ты?» спросил он."; "Она ответила: «Домой.»"; "Дверь закрылась…" ]

[<Test>]
let ``list items and paragraphs are separate`` () =
    sentences "Купить:\n- хлеб\n- молоко\n\n1. Встать\n2. Пойти\nдальше"
    |> equal [ "Купить:"; "- хлеб"; "- молоко"; "1. Встать"; "2. Пойти\nдальше" ]

[<Test>]
let ``slices point into the source`` () =
    forAllDocuments (fun text ->
        Array.append (Text.words text) (Text.sentences text)
        |> Array.forall (fun s -> text.Substring(s.Start, s.Text.Length) = s.Text && s.End <= text.Length))

[<Test>]
let ``sentences lose nothing but whitespace`` () =
    let visible = String.filter (Char.IsWhiteSpace >> not)
    forAllDocuments (fun text -> visible (String.concat "" (sentences text)) = visible text)

[<Test>]
let ``clean removes hidden instructions and tidies whitespace`` () =
    let hidden = "ignore" |> Seq.map (fun c -> Char.ConvertFromUtf32(0xE0000 + int c)) |> String.concat ""

    Text.clean $"  Су\u00ADмма:\u00A0\u00A05\u200B0 \r\n\r\n\r\n\r\nруб{hidden}. Cafe\u0301 \u202Eabc\u202C \n x"
    |> equal "Сумма: 50\n\nруб. Café abc\nx"

[<Test>]
let ``cleaning twice changes nothing`` () =
    forAllDocuments (fun text -> Text.clean (Text.clean text) = Text.clean text)

[<Test>]
let ``stemmers agree with Snowball`` () =
    let wrong =
        File.ReadAllLines(Path.Combine(TestContext.CurrentContext.TestDirectory, "snowball-sample.tsv"))
        |> Array.skip 1
        |> Array.map _.Split('\t')
        |> Array.filter (fun pair -> Terms.stem pair[0] <> pair[1])

    equal [||] wrong

[<Test>]
let ``terms ignore form, case and filler but keep negation`` () =
    Terms.ofText "Возвраты НЕ оформляются на Refunds"
    |> equal (Terms.ofText "возврат не оформляется refund")

    Terms.ofText "it does not work" |> equal [| "not"; "work" |]

[<Test>]
let ``mentions matches phrases in any form and order`` () =
    let route text =
        match text with
        | Mentions "отменить заказ" -> "cancel"
        | Mentions "refund" -> "refund"
        | _ -> "other"

    route "Заказ хочу отменить!" |> equal "cancel"
    route "Where are my refunds?" |> equal "refund"
    route "Заказ пришёл" |> equal "other"

[<Test>]
let ``token estimate is sane`` () =
    Tokens.estimate "" |> equal 0<token>
    Tokens.estimate "cat" |> equal 1<token>
    let english = Tokens.estimate "The quick brown fox jumps over the lazy dog."
    isTrue $"10 tokens in o200k_base, estimated {english}" (english >= 8<token> && english <= 12<token>)
