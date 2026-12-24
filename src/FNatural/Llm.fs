namespace FNatural

open System
open System.Runtime.ExceptionServices
open System.Text.Json
open System.Text.Json.Nodes
open Microsoft.Extensions.AI

[<RequireQualifiedAccess>]
type Role =
    | System
    | User
    | Assistant

type Message = { Role: Role; Text: string }

type Request =
    { Messages: Message list
      /// The JSON Schema the reply has to follow; None asks for plain text.
      Schema: JsonObject option }

/// A language model is just a function, so wrapping, replacing and testing one takes no framework.
type Llm = Request -> Async<string>

/// The model stopped before it finished: it ran out of tokens, refused, or could not follow the schema.
exception LlmStopped of reason: string with
    override e.Message = $"The model stopped before finishing its reply: {e.reason}."

/// The model kept answering with something that does not fit the type.
type BadReply =
    { Reply: string
      Errors: string list }

[<RequireQualifiedAccess>]
module Llm =

    let system text = { Role = Role.System; Text = text }
    let user text = { Role = Role.User; Text = text }
    let assistant text = { Role = Role.Assistant; Text = text }

    /// Async.AwaitTask hides a failure inside an AggregateException; callers want the provider's own exception.
    let private awaitTask task =
        async {
            try
                return! Async.AwaitTask task
            with :? AggregateException as error when error.InnerExceptions.Count = 1 ->
                ExceptionDispatchInfo.Throw error.InnerExceptions[0]
                return Unchecked.defaultof<_>
        }

    /// Any provider with a Microsoft.Extensions.AI client: Anthropic, OpenAI, Azure, Ollama and others.
    /// The options set what a provider needs, such as the limit of output tokens.
    let ofChatClientWith (options: ChatOptions) (client: IChatClient) : Llm =
        fun request ->
            async {
                let! cancellation = Async.CancellationToken
                let options = options.Clone()

                match request.Schema with
                | Some schema ->
                    let schema = JsonSerializer.SerializeToElement<JsonNode> schema
                    options.ResponseFormat <- ChatResponseFormat.ForJsonSchema(schema, "reply")
                | None -> ()

                let messages =
                    [ for m in request.Messages do
                          let role =
                              match m.Role with
                              | Role.System -> ChatRole.System
                              | Role.User -> ChatRole.User
                              | Role.Assistant -> ChatRole.Assistant

                          ChatMessage(role, m.Text) ]

                let! response = client.GetResponseAsync(messages, options, cancellation) |> awaitTask

                let reason = response.FinishReason

                if reason.HasValue && reason.Value <> ChatFinishReason.Stop then
                    raise (LlmStopped reason.Value.Value)

                return response.Text
            }

    let ofChatClient (client: IChatClient) : Llm = ofChatClientWith (ChatOptions()) client

    /// Hides personal data before a request leaves and restores it in the reply.
    /// The model sees `[EMAIL_1]`; your code sees the address.
    let hiding (rules: Rule list) (llm: Llm) : Llm =
        fun request ->
            async {
                let hidden, secrets = request.Messages |> List.map _.Text |> Redact.hideAll rules

                let! reply =
                    llm
                        { request with
                            Messages = List.map2 (fun (m: Message) text -> { m with Text = text }) request.Messages hidden }

                // Inside JSON a value must stay a valid part of a string.
                let escape (value: string) =
                    if request.Schema.IsSome then
                        JsonEncodedText.Encode(value, Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping).Value
                    else
                        value

                return Redact.reveal (secrets |> Map.map (fun _ value -> escape value)) reply
            }

    /// Describes the schema in the prompt instead of the request, for models without structured outputs.
    let schemaInPrompt (llm: Llm) : Llm =
        fun request ->
            match request.Schema with
            | None -> llm request
            | Some schema ->
                let instruction =
                    system $"Reply only with JSON that follows this JSON Schema, without comments:\n{schema.ToJsonString()}"

                llm
                    { Messages = instruction :: request.Messages
                      Schema = None }

    /// Asks for a value of an F# type. When the reply does not fit the type or does not pass `validate`, shows
    /// the model the exact errors and lets it try again, up to `attempts` replies in all.
    let askWith
        (attempts: int)
        (validate: 'T -> Result<'T, string list>)
        (messages: Message list)
        (llm: Llm)
        : Async<Result<'T, BadReply>> =
        let schema = Json.schema<'T> ()

        let rec attempt left messages =
            async {
                let! reply = llm { Messages = messages; Schema = Some schema }

                match Json.parse<'T> reply |> Result.bind validate with
                | Ok value -> return Ok value
                | Error errors when left <= 1 -> return Error { Reply = reply; Errors = errors }
                | Error errors ->
                    let problems = errors |> List.map (sprintf "- %s") |> String.concat "\n"

                    return!
                        attempt
                            (left - 1)
                            (messages
                             @ [ assistant (if String.IsNullOrWhiteSpace reply then "(empty reply)" else reply)
                                 user $"This reply cannot be used:\n{problems}\nSend the whole corrected JSON again." ])
            }

        attempt attempts messages

    /// Asks for a value of an F# type, correcting the model once if needed:
    /// `llm |> Llm.ask<Invoice> $"Extract the invoice:\n{text}"`.
    let ask<'T> (prompt: string) (llm: Llm) : Async<Result<'T, BadReply>> =
        askWith 2 Ok [ user prompt ] llm
