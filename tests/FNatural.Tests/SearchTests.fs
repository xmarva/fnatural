module FNatural.Tests.SearchTests

open System
open FNatural
open FNatural.Tests.Testing
open NUnit.Framework

let private items hits = hits |> List.map _.Item

[<Test>]
let ``search finds other forms of the words`` () =
    let index =
        Search.index
            id
            [ "Доставка бесплатна при заказе от 3000 рублей"
              "Возвраты принимаются в течение 30 дней"
              "Deployments are rolled back automatically" ]

    index |> Search.find 5 "как оформить возврат" |> items |> equal [ "Возвраты принимаются в течение 30 дней" ]
    index |> Search.find 5 "deployment rollback" |> items |> equal [ "Deployments are rolled back automatically" ]
    index |> Search.find 5 "квантовая физика" |> equal []
    index |> Search.find 5 "и на в" |> equal []

[<Test>]
let ``rare words and short items weigh more`` () =
    let index = Search.index id [ "error error log"; "error in payment gateway"; "error"; "error log for the whole week" ]
    index |> Search.find 1 "payment error" |> items |> equal [ "error in payment gateway" ]
    index |> Search.find 4 "log" |> items |> equal [ "error error log"; "error log for the whole week" ]

[<Test>]
let ``an empty index finds nothing`` () =
    Search.index id [] |> Search.find 5 "anything" |> equal []

[<Test>]
let ``nearest ranks by cosine`` () =
    [ "opposite", [| -1f; 0f |]; "same", [| 5f; 0f |]; "between", [| 1f; 1f |]; "zero", [| 0f; 0f |] ]
    |> Search.nearest 3 [| 1f; 0f |]
    |> items
    |> equal [ "same"; "between"; "zero" ]

    throws<ArgumentException> (fun () -> Search.similarity [| 1f |] [| 1f; 2f |] |> ignore) |> ignore

[<Test>]
let ``fuse prefers what both rankings agree on`` () =
    let ranking = List.map (fun item -> { Item = item; Score = 1.0 })
    Search.fuse 2 [ ranking [ "a"; "b"; "c" ]; ranking [ "d"; "b"; "e" ] ] |> items |> List.head |> equal "b"

type private Topic =
    | Billing
    | Technical

let private examples =
    [ for thing in [ "invoice"; "payment"; "card"; "refund"; "subscription" ] do
          for text in [ $"question about my {thing}"; $"the {thing} was charged twice"; $"wrong amount on {thing}" ] do
              Billing, text
      for thing in [ "app"; "server"; "login page"; "export"; "screen" ] do
          for text in [ $"the {thing} crashes"; $"{thing} shows an error"; $"cannot open the {thing}" ] do
              Technical, text ]

[<Test>]
let ``classifier learns labels of any type and admits doubt`` () =
    let classifier = Classifier.train examples
    Classifier.decide 0.8 classifier "I was charged twice for the invoice" |> equal (Sure Billing)
    Classifier.decide 0.8 classifier "server crashes with an error" |> equal (Sure Technical)

    match Classifier.decide 0.8 classifier "bonjour" with
    | Unsure ranked -> ranked |> List.sumBy _.Confidence |> fun sum -> isTrue "sums to one" (abs (sum - 1.0) < 1e-9)
    | Sure label -> Assert.Fail $"Unknown words were labelled {label}"

[<Test>]
let ``cutoff keeps the promised accuracy or refuses`` () =
    match Classifier.cutoff 0.95 examples with
    | Some cutoff -> isTrue $"{cutoff}" (cutoff > 0.0 && cutoff <= 1.0)
    | None -> Assert.Fail "These examples are easy to tell apart"

    let noise = [ for i in 0..29 -> i % 2 = 0, "the same text" ]
    Classifier.cutoff 0.95 noise |> equal None

[<Test>]
let ``negation changes the class`` () =
    let classifier =
        Classifier.train
            [ "good", "понравилось"; "good", "очень понравилось"; "good", "мне понравилось качество"
              "bad", "не понравилось"; "bad", "совсем не понравилось"; "bad", "качество не понравилось" ]

    (Classifier.rank classifier "не понравилось" |> List.head).Label |> equal "bad"
    (Classifier.rank classifier "понравилось" |> List.head).Label |> equal "good"
