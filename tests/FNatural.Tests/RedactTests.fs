module FNatural.Tests.RedactTests

open System
open FNatural
open FNatural.Tests.Testing
open NUnit.Framework

let private hidden text = (Redact.hide Redact.standard text).Text

[<Test>]
let ``personal data is replaced, the same value by the same placeholder`` () =
    let result =
        Redact.hide Redact.standard "Пишите на ivan@mail.ru или +7 (912) 345-67-89. Дубль: ivan@mail.ru, петр@почта.рф."

    result.Text |> equal "Пишите на [EMAIL_1] или [PHONE_1]. Дубль: [EMAIL_1], [EMAIL_2]."
    result.Secrets["[PHONE_1]"] |> equal "+7 (912) 345-67-89"

[<Test>]
let ``every standard rule works`` () =
    for text, expected in
        [ "4111 1111 1111 1111", "[CARD_1]"
          "GB82 WEST 1234 5698 7654 32", "[IBAN_1]"
          "112-233-445 95", "[SNILS_1]"
          "ИНН 7707083893", "ИНН [INN_1]"
          "ИНН 500100732259", "ИНН [INN_1]"
          "паспорт 45 08 123456", "паспорт [PASSPORT_1]"
          "from 192.168.0.1.", "from [IP_1]."
          "89123456789", "[PHONE_1]"
          "call (415) 555-2671 now", "call [PHONE_1] now"
          "+44 20 7946 0958", "[PHONE_1]"
          "key ghp_" + String.replicate 36 "a", "key [KEY_1]"
          "sk-ant-api03-abcdefghijklmnop", "[KEY_1]" ] do
        hidden text |> equal expected

[<Test>]
let ``ordinary numbers are left alone`` () =
    for text in
        [ "4111 1111 1111 1112"
          "999.1.1.1"
          "встреча 2026-01-31 в 10:30"
          "в 2020-2021 годах, 1 000 000 рублей"
          "заказ 1234567890"
          "версия 10.0.405"
          "№ 123-456" ] do
        hidden text |> equal text

[<Test>]
let ``reveal undoes hide`` () =
    forAllDocuments (fun text ->
        let result = Redact.hide Redact.standard text
        Redact.reveal result.Secrets result.Text = text)

[<Test>]
let ``a placeholder already in the text is not taken over`` () =
    let result = Redact.hide Redact.standard "[EMAIL_1] is not a@b.com"
    result.Text |> equal "[EMAIL_1] is not [EMAIL_2]"
    Redact.reveal result.Secrets result.Text |> equal "[EMAIL_1] is not a@b.com"

[<Test>]
let ``long runs without spaces do not hang`` () =
    let watch = Diagnostics.Stopwatch.StartNew()

    for run in [ "a"; "."; "1"; "a-"; "[a_"; "eyJ-" ] do
        let text = String.replicate 100_000 run
        hidden text |> ignore
        Text.sentences text |> ignore
        Text.clean text |> ignore

    isTrue $"took {watch.Elapsed}" (watch.Elapsed < TimeSpan.FromSeconds 5.0)

[<Test>]
let ``own rules are one line`` () =
    let order = Redact.rule "order" @"ORD-\d+"
    (Redact.hide [ order ] "Где ORD-42?").Text |> equal "Где [ORDER_1]?"
    throws<ArgumentException> (fun () -> Redact.rule "two words" "x" |> ignore) |> ignore
