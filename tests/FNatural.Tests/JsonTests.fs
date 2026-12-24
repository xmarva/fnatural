module FNatural.Tests.JsonTests

open System
open System.Text.Json.Nodes
open FNatural
open FNatural.Tests.Testing
open NUnit.Framework
open System.ComponentModel // after NUnit, which has a Description of its own

[<Measure>]
type rub

type Email = Email of string

type Priority =
    | Low
    | [<Description "Needs an answer today">] High

type Payment =
    | Cash
    | Card of last4: string
    | Transfer of bank: string * amount: decimal<rub>

type Order =
    { [<Description "Order number as written">]
      Id: int
      Customer: Email
      Priority: Priority
      Payment: Payment
      Comment: string option
      DueDate: DateOnly option
      Items: string list
      Prices: Map<string, float> }

type Tree = { Value: int; Children: Tree list }

let private sameJson (expected: string) (actual: JsonObject) =
    if not (JsonNode.DeepEquals(JsonNode.Parse expected, actual)) then
        Assert.Fail $"Expected:\n{expected}\n\nActual:\n{actual.ToJsonString()}"

[<Test>]
let ``schema describes records, unions, options and maps`` () =
    Json.schema<Order> ()
    |> sameJson
        """{
          "type": "object",
          "properties": {
            "id": { "type": "integer", "description": "Order number as written" },
            "customer": { "type": "string" },
            "priority": { "type": "string", "enum": ["Low", "High"], "description": "High: Needs an answer today" },
            "payment": { "anyOf": [
              { "type": "object", "properties": { "case": { "type": "string", "const": "Cash" } },
                "required": ["case"], "additionalProperties": false },
              { "type": "object", "properties": { "case": { "type": "string", "const": "Card" }, "last4": { "type": "string" } },
                "required": ["case", "last4"], "additionalProperties": false },
              { "type": "object", "properties": { "case": { "type": "string", "const": "Transfer" }, "bank": { "type": "string" }, "amount": { "type": "number" } },
                "required": ["case", "bank", "amount"], "additionalProperties": false } ] },
            "comment": { "type": ["string", "null"] },
            "dueDate": { "type": ["string", "null"], "format": "date" },
            "items": { "type": "array", "items": { "type": "string" } },
            "prices": { "type": "array", "items": {
              "type": "object", "properties": { "key": { "type": "string" }, "value": { "type": "number" } },
              "required": ["key", "value"], "additionalProperties": false } }
          },
          "required": ["id", "customer", "priority", "payment", "comment", "dueDate", "items", "prices"],
          "additionalProperties": false
        }"""

let private order =
    """{"id": 7, "customer": "a@b.ru", "priority": "High", "payment": {"case": "Transfer", "bank": "T", "amount": 10.50},
        "comment": null, "dueDate": "2026-01-31", "items": ["x", "y"], "prices": [{"key": "x", "value": 1.5}]}"""

[<Test>]
let ``a reply becomes a value`` () =
    Json.parse<Order> order
    |> equal (
        Ok
            { Id = 7
              Customer = Email "a@b.ru"
              Priority = High
              Payment = Transfer("T", 10.50m<rub>)
              Comment = None
              DueDate = Some(DateOnly(2026, 1, 31))
              Items = [ "x"; "y" ]
              Prices = Map [ "x", 1.5 ] }
    )

[<Test>]
let ``all errors are reported with their places`` () =
    """{"id": 7.5, "customer": null, "priority": "Urgent", "payment": {"case": "Card"}, "dueDate": "tomorrow",
        "items": ["x", 5], "prices": []}"""
    |> Json.parse<Order>
    |> equal (
        Error
            [ "$.id: expected a whole number from -2147483648 to 2147483647, got 7.5"
              "$.customer: expected a string, got null"
              "$.priority: expected one of Low, High, got \"Urgent\""
              "$.payment.last4: missing"
              "$.dueDate: expected a date like 2026-01-31, got \"tomorrow\""
              "$.items[1]: expected a string, got 5" ]
    )

[<Test>]
let ``anything but an object is wrapped at the root`` () =
    Json.schema<Priority list> ()
    |> sameJson
        """{ "type": "object", "required": ["value"], "additionalProperties": false, "properties": { "value": {
             "type": "array", "items": { "type": "string", "enum": ["Low", "High"], "description": "High: Needs an answer today" } } } }"""

    Json.parse<Priority list> """{"value": ["Low", "High"]}""" |> equal (Ok [ Low; High ])
    Json.parse<Priority list> """["Low"]""" |> equal (Ok [ Low ])
    Json.parse<Payment> """{"value": {"case": "Cash"}}""" |> equal (Ok Cash)
    Json.parse<Payment> """{"case": "Cash"}""" |> equal (Ok Cash)
    Json.parse<int option> """{"value": null}""" |> equal (Ok None)

[<Test>]
let ``json is found inside prose, reasoning and code blocks`` () =
    for reply in
        [ "```json\n[1, 2]\n```"
          "Sure! Here it is:\n\n```\n{\"value\": [1, 2,]}\n```\nAnything else?"
          "<think>maybe [3] or {x}?</think> The answer is [1, 2]."
          "Use { to open. {\"value\": [1, 2]}"
          "{\"value\": [1, /* two */ 2]}" ] do
        Json.parse<int list> reply |> equal (Ok [ 1; 2 ])

    Json.parse<string list> "It is {\"value\": [\"a } b\", \"\\\"{\"]}" |> equal (Ok [ "a } b"; "\"{" ])

[<Test>]
let ``cut off or absent json is an error`` () =
    for reply in [ ""; "I cannot help with that."; "{\"value\": [1, 2" ] do
        Json.parse<int list> reply |> equal (Error [ "$: no complete JSON found in the reply" ])

[<Test>]
let ``time without an offset is utc`` () =
    let expected = DateTimeOffset(2026, 1, 31, 12, 0, 0, TimeSpan.Zero)
    Json.parse<DateTimeOffset> "\"2026-01-31T12:00:00\"" |> equal (Ok expected)
    Json.parse<DateTimeOffset> "\"2026-01-31T15:00:00+03:00\"" |> equal (Ok expected)
    isTrue "not ISO" (Json.parse<DateTimeOffset> "\"01/02/2026\"" |> Result.isError)

type private Hidden = { Secret: int }

[<Test>]
let ``types a model cannot be asked for are rejected at once`` () =
    let rejects (action: unit -> unit) (reason: string) =
        let error = throws<NotSupportedException> action
        isTrue $"{error}" ((string error).Contains reason)

    rejects (fun () -> Json.schema<Tree> () |> ignore) "contains itself"
    rejects (fun () -> Json.schema<int option option> () |> ignore) "nested option"
    rejects (fun () -> Json.schema<Map<int, string>> () |> ignore) "string keys"
    rejects (fun () -> Json.schema<Hidden> () |> ignore) "private"
