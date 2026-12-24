// The half that needs no language model. From the repository root:
//   dotnet build src/FNatural -c Release
//   dotnet fsi examples/offline.fsx
#r "nuget: Microsoft.Extensions.AI.Abstractions, 11.1.0"
#r "../src/FNatural/bin/Release/net10.0/FNatural.dll"

open FNatural

let policy =
    """# Возврат

Товар можно вернуть в течение 30 дней после покупки. Нужен чек или номер заказа.
Деньги приходят на карту за 5 рабочих дней. Подарочные сертификаты возврату не подлежат.

# Доставка

Доставка бесплатна при заказе от 3000 рублей. По Москве привозим за 1 день, по России за 3–7 дней.
"""

printfn "== Search: finds 'вернуть' and 'деньги' in any grammatical form"

let chunks = Chunk.split "policy.md" policy
let index = chunks |> Search.index _.Titled

for hit in index |> Search.find 2 "когда вернутся мои деньги?" do
    printfn $"%.2f{hit.Score}  {hit.Item.Headings}  {hit.Item.Tokens} tokens"

printfn "\n== Triage: answers the easy tickets itself, passes on the rest"

type Topic =
    | Refund
    | Delivery

let examples =
    [ Refund, "Хочу вернуть товар"
      Refund, "Как оформить возврат?"
      Refund, "Верните деньги за заказ"
      Refund, "Возврат денег на карту"
      Refund, "Не подошёл размер, хочу вернуть"
      Delivery, "Где мой заказ?"
      Delivery, "Когда привезут посылку?"
      Delivery, "Курьер не приехал"
      Delivery, "Сколько стоит доставка в Казань?"
      Delivery, "Доставка задерживается" ]

let classifier = Classifier.train examples

for ticket in [ "Курьер задерживается, где доставка?"; "Хочу оформить возврат денег"; "Есть ли у вас вакансии?" ] do
    match Classifier.decide 0.9 classifier ticket with
    | Sure topic -> printfn $"{topic, -10} {ticket}"
    | Unsure _ -> printfn $"""{"ask LLM", -10} {ticket}"""

printfn "\n== Redaction: what leaves, and what comes back"

let safe = Redact.hide Redact.standard "Я ivan@mail.ru, +7 912 345-67-89, верните на 4111 1111 1111 1111"
printfn $"{safe.Text}"
printfn $"""{Redact.reveal safe.Secrets "Напишем на [EMAIL_1]."}"""

printfn "\n== Quotes: did the document really say that?"

for quote in
    [ "вернуть в течение 30 дней"
      "Деньги приходят на карту за 15 рабочих дней"
      "Подарочные сертификаты возврату подлежат"
      "Дарим скидку 10% постоянным клиентам" ] do
    match Quote.check policy quote with
    | Verbatim place -> printfn $"exact    «{quote}» at {place.Start}"
    | Altered(_, changes) ->
        let shown = changes |> List.map (fun c -> $"'{c.Source}' became '{c.Quote}'") |> String.concat ", "
        printfn $"altered  «{quote}»: {shown}"
    | Missing -> printfn $"missing  «{quote}»"
