namespace FNatural

open System
open System.Collections.Concurrent
open System.ComponentModel
open System.Globalization
open System.Reflection
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions
open Microsoft.FSharp.Reflection

/// JSON Schema for F# types, and strict reading of JSON back into them. Supports records, unions, options,
/// lists, arrays, sets, maps with string keys, strings, numbers, booleans, dates and GUIDs.
/// Describe types, fields and cases to the model with `[<Description "...">]`.
[<RequireQualifiedAccess>]
module Json =

    /// How one type looks in a schema and how it is read. Schemas are functions, as a JsonNode has one parent.
    type private Shape =
        { Schema: unit -> JsonObject
          /// Values are nullable because None is represented by null.
          Read: string -> JsonElement -> Result<objnull, string list>
          /// What to use when the property is absent; None makes it an error.
          Absent: objnull option }

    let private node (value: string) : JsonNode = Unchecked.nonNull (JsonValue.Create value)
    let private object' (properties: (string * JsonNode) list) =
        let result = JsonObject()
        properties |> List.iter result.Add
        result
    let private array' (items: JsonNode seq) : JsonNode =
        let result = JsonArray()
        items |> Seq.iter result.Add
        result

    let private shorten (element: JsonElement) =
        let raw = element.GetRawText()
        if raw.Length > 60 then raw.Substring(0, 60) + "…" else raw

    let private mismatch path expected element = Error [ $"{path}: expected {expected}, got {shorten element}" ]

    /// Turns results into the result of all values, or of all errors: a model fixes several at once.
    let private collect (results: Result<'a, string list> seq) : Result<'a[], string list> =
        let results = Seq.toArray results
        let errors = [ for r in results do match r with Error e -> yield! e | Ok _ -> () ]

        if errors.IsEmpty then
            Ok [| for r in results do match r with Ok v -> v | Error _ -> () |]
        else
            Error errors

    let private describe (attributes: obj seq) =
        attributes |> Seq.tryPick (function :? DescriptionAttribute as d -> Some d.Description | _ -> None)

    let private describeMember (m: MemberInfo) = describe (m.GetCustomAttributes true)

    let private withDescription (text: string option) (schema: JsonObject) =
        match text with
        | Some text ->
            let own =
                match schema["description"] with
                | null -> ""
                | existing -> " " + existing.GetValue<string>()

            schema["description"] <- node (text + own)
        | None -> ()

        schema

    let private camelCase (name: string) = JsonNamingPolicy.CamelCase.ConvertName name

    let private tryProperty (name: string) (element: JsonElement) =
        match element.TryGetProperty name with
        | true, value -> Some value
        | _ ->
            element.EnumerateObject()
            |> Seq.tryFind (fun p -> p.Name.Equals(name, StringComparison.OrdinalIgnoreCase))
            |> Option.map _.Value

    let private scalar jsonType format expected (read: JsonElement -> objnull option) =
        { Schema =
            fun () ->
                object' [ "type", node jsonType
                          match format with
                          | Some f -> "format", node f
                          | None -> () ]
          Read =
            fun path element ->
                match read element with
                | Some value -> Ok value
                | None -> mismatch path expected element
          Absent = None }

    let private ofString format expected (parse: string -> bool * 'a) =
        scalar "string" (Some format) expected (fun e ->
            match e.ValueKind with
            | JsonValueKind.String ->
                match parse (e.GetString() |> Option.ofObj |> Option.defaultValue "") with
                | true, value -> Some(box value)
                | _ -> None
            | _ -> None)

    /// Only ISO 8601 is accepted; a time without an offset is taken as UTC.
    let private timestamp (parse: string -> objnull) =
        scalar "string" (Some "date-time") "a date and time like 2026-01-31T12:00:00Z" (fun e ->
            if e.ValueKind = JsonValueKind.String && fst (e.TryGetDateTimeOffset()) then
                Some(parse (string (e.GetString())))
            else
                None)

    let private wholeNumber (minimum: decimal) (maximum: decimal) (convert: decimal -> objnull) =
        scalar "integer" None $"a whole number from {minimum} to {maximum}" (fun e ->
            match e.ValueKind with
            | JsonValueKind.Number ->
                match e.TryGetDecimal() with
                | true, d when d = Decimal.Truncate d && d >= minimum && d <= maximum -> Some(convert d)
                | _ -> None
            | _ -> None)

    let private number (convert: JsonElement -> bool * 'a) =
        scalar "number" None "a number" (fun e ->
            match e.ValueKind with
            | JsonValueKind.Number ->
                match convert e with
                | true, value -> Some(box value)
                | _ -> None
            | _ -> None)

    let private scalars: Map<string, Shape> =
        let text = scalar "string" None "a string" (fun e ->
            if e.ValueKind = JsonValueKind.String then Some(box (e.GetString())) else None)

        let flag = scalar "boolean" None "true or false" (fun e ->
            match e.ValueKind with
            | JsonValueKind.True -> Some(box true)
            | JsonValueKind.False -> Some(box false)
            | _ -> None)

        let invariant = CultureInfo.InvariantCulture

        [ typeof<string>, text
          typeof<bool>, flag
          typeof<int>, wholeNumber (decimal Int32.MinValue) (decimal Int32.MaxValue) (int >> box)
          typeof<int64>, wholeNumber (decimal Int64.MinValue) (decimal Int64.MaxValue) (int64 >> box)
          typeof<float>, number _.TryGetDouble()
          typeof<float32>, number _.TryGetSingle()
          typeof<decimal>, number _.TryGetDecimal()
          typeof<Guid>, ofString "uuid" "a UUID" (fun s -> Guid.TryParse s)
          typeof<DateOnly>,
          ofString "date" "a date like 2026-01-31" (fun s ->
              DateOnly.TryParseExact(s, "yyyy-MM-dd", invariant, DateTimeStyles.None))
          typeof<DateTimeOffset>,
          timestamp (fun s -> box (DateTimeOffset.Parse(s, invariant, DateTimeStyles.AssumeUniversal)))
          typeof<DateTime>,
          timestamp (fun s -> box (DateTimeOffset.Parse(s, invariant, DateTimeStyles.AssumeUniversal).UtcDateTime)) ]
        |> List.map (fun (t, shape) -> string t.FullName, shape)
        |> Map

    /// Names of the fields of a union case: F# calls unnamed ones Item, or Item1, Item2 and so on.
    let private caseFieldName (field: PropertyInfo) =
        if Regex.IsMatch(field.Name, @"^Item\d*$") then
            field.Name.Replace("Item", "value")
        else
            camelCase field.Name

    let private unsupported (t: Type) reason : 'a =
        raise (NotSupportedException $"{t.Name} cannot be described to a model: {reason}")

    /// Turns `obj` values into a typed collection by calling a generic function of FSharp.Core.
    type private Collections =
        static member List<'a>(items: objnull[]) : objnull = items |> Seq.map unbox<'a> |> List.ofSeq |> box
        static member Array<'a>(items: objnull[]) : objnull = items |> Array.map unbox<'a> |> box
        static member Set<'a when 'a: comparison>(items: objnull[]) : objnull = items |> Seq.map unbox<'a> |> Set.ofSeq |> box

        static member Map<'a>(items: objnull[]) : objnull =
            items |> Seq.map unbox<string * 'a> |> Map.ofSeq |> box

        static member Pair<'a>(key: string, value: objnull) : objnull = box (key, unbox<'a> value)

    let private callGeneric name (t: Type) (arguments: objnull[]) : objnull =
        let flags = BindingFlags.Static ||| BindingFlags.NonPublic ||| BindingFlags.Public

        match typeof<Collections>.GetMethod(name, flags) with
        | null -> invalidOp name
        | m -> m.MakeGenericMethod(t).Invoke(null, arguments)

    let private cache = ConcurrentDictionary<Type, Shape>()

    let rec private shapeOf (parents: Type list) (t: Type) : Shape =
        match cache.TryGetValue t with
        | true, shape -> shape
        | _ ->
            if List.contains t parents then
                unsupported t "it contains itself, which providers reject. Return a flat list with parent ids instead."

            let shape = build (t :: parents) t
            cache[t] <- shape
            shape

    and private build parents t : Shape =
        let generic =
            if t.IsGenericType then
                Some(t.GetGenericTypeDefinition(), t.GetGenericArguments())
            else
                None

        match scalars.TryFind(string t.FullName), generic with
        | Some shape, _ -> shape
        | None, Some(definition, [| item |]) when definition = typedefof<_ option> -> optionShape parents t item
        | None, Some(definition, [| item |]) when definition = typedefof<_ list> -> listShape "List" parents item
        | None, Some(definition, [| item |]) when definition = typedefof<Set<_>> -> listShape "Set" parents item
        | None, Some(definition, [| key; value |]) when definition = typedefof<Map<_, _>> && key = typeof<string> ->
            mapShape parents value
        | None, _ when t.IsArray -> listShape "Array" parents (Unchecked.nonNull (t.GetElementType()))
        | None, _ when FSharpType.IsRecord t -> recordShape parents t
        | None, _ when FSharpType.IsUnion t -> unionShape parents t
        | _ ->
            if FSharpType.IsRecord(t, true) || FSharpType.IsUnion(t, true) then
                unsupported t "its definition is private. Read a public type and convert it."
            else
                unsupported t "use records, unions, options, lists, maps with string keys and basic types."

    and private optionShape parents t item =
        if item.IsGenericType && item.GetGenericTypeDefinition() = typedefof<_ option> then
            unsupported t "null could mean either level of a nested option."

        let inner = shapeOf parents item
        let some = FSharpType.GetUnionCases t |> Array.find (fun c -> c.Name = "Some")
        let make = FSharpValue.PreComputeUnionConstructor some

        { Schema =
            fun () ->
                let schema = inner.Schema()

                match schema["type"] with
                | :? JsonValue as single when isNull schema["enum"] ->
                    schema["type"] <- array' [ single.DeepClone(); node "null" ]
                    schema
                | _ -> object' [ "anyOf", array' [ schema; object' [ "type", node "null" ] ] ]
          Read =
            fun path element ->
                if element.ValueKind = JsonValueKind.Null then
                    Ok(null)
                else
                    inner.Read path element |> Result.map (fun value -> make [| value |])
          Absent = Some(null) }

    and private listShape kind parents item =
        let inner = shapeOf parents item

        { Schema = fun () -> object' [ "type", node "array"; "items", inner.Schema() ]
          Read =
            fun path element ->
                if element.ValueKind <> JsonValueKind.Array then
                    mismatch path "an array" element
                else
                    element.EnumerateArray()
                    |> Seq.mapi (fun i item -> inner.Read $"{path}[{i}]" item)
                    |> collect
                    |> Result.map (fun items -> callGeneric kind item [| items |])
          Absent = None }

    /// Providers forbid objects with arbitrary keys, so a map travels as a list of pairs.
    and private mapShape parents value =
        let inner = shapeOf parents value
        let key = scalars[string typeof<string>.FullName]

        let pair () =
            object' [ "type", node "object"
                      "properties", object' [ "key", key.Schema(); "value", inner.Schema() ]
                      "required", array' [ node "key"; node "value" ]
                      "additionalProperties", JsonValue.Create false ]

        let readPair path (element: JsonElement) =
            match readFields path element [| "key", key; "value", inner |] with
            | Ok [| k; v |] -> Ok(callGeneric "Pair" value [| k; v |])
            | Ok _ -> mismatch path "a key and a value" element
            | Error errors -> Error errors

        { Schema = fun () -> object' [ "type", node "array"; "items", pair () ]
          Read =
            fun path element ->
                if element.ValueKind <> JsonValueKind.Array then
                    mismatch path "an array of keys and values" element
                else
                    element.EnumerateArray()
                    |> Seq.mapi (fun i item -> readPair $"{path}[{i}]" item)
                    |> collect
                    |> Result.map (fun pairs -> callGeneric "Map" value [| pairs |])
          Absent = None }

    and private readFields path (element: JsonElement) (fields: (string * Shape)[]) =
        if element.ValueKind <> JsonValueKind.Object then
            mismatch path "an object" element
        else
            fields
            |> Seq.map (fun (name, shape) ->
                match tryProperty name element, shape.Absent with
                | Some value, _ -> shape.Read $"{path}.{name}" value
                | None, Some absent -> Ok absent
                | None, None -> Error [ $"{path}.{name}: missing" ])
            |> collect

    and private fieldShapes parents name (properties: PropertyInfo[]) =
        [| for p in properties -> name p, shapeOf parents p.PropertyType, describeMember p |]

    and private objectSchema tag (fields: (string * Shape * string option)[]) =
        let properties =
            [ match tag with
              | Some case -> "case", (object' [ "type", node "string"; "const", node case ] :> JsonNode)
              | None -> ()

              for name, shape, description in fields do
                  name, withDescription description (shape.Schema()) ]

        object' [ "type", node "object"
                  "properties", object' properties
                  "required", array' (properties |> List.map (fst >> node))
                  "additionalProperties", JsonValue.Create false ]

    and private recordShape parents t =
        let fields = fieldShapes parents (fun p -> camelCase p.Name) (FSharpType.GetRecordFields t)
        let make = FSharpValue.PreComputeRecordConstructor t
        let readable = fields |> Array.map (fun (name, shape, _) -> name, shape)

        { Schema = fun () -> objectSchema None fields |> withDescription (describeMember t)
          Read = fun path element -> readFields path element readable |> Result.map make
          Absent = None }

    and private unionShape parents t =
        let cases = FSharpType.GetUnionCases t
        let sameName (a: string) (b: string) = a.Equals(b, StringComparison.OrdinalIgnoreCase)
        let about (case: UnionCaseInfo) = describe (case.GetCustomAttributes())
        let names = cases |> Array.map _.Name |> String.concat ", "

        let tryCase (element: JsonElement) =
            if element.ValueKind = JsonValueKind.String then
                cases |> Array.tryFind (fun c -> sameName c.Name (string (element.GetString())))
            else
                None

        match cases with
        // A wrapper such as `type Email = Email of string` is invisible in JSON.
        | [| only |] when only.GetFields().Length = 1 ->
            let inner = shapeOf parents (only.GetFields()[0]).PropertyType
            let make = FSharpValue.PreComputeUnionConstructor only
            let description = describeMember t |> Option.orElse (about only)

            { Schema = fun () -> inner.Schema() |> withDescription description
              Read = fun path element -> inner.Read path element |> Result.map (fun value -> make [| value |])
              Absent = None }
        // Cases without data are an enumeration. JSON Schema cannot describe its values, so the type does.
        | _ when cases |> Array.forall (fun c -> c.GetFields().Length = 0) ->
            let values = cases |> Array.map (fun c -> c.Tag, FSharpValue.MakeUnion(c, [||])) |> Map
            let explained = [ for c in cases do match about c with Some d -> $"{c.Name}: {d}" | None -> () ]

            { Schema =
                fun () ->
                    object' [ "type", node "string"; "enum", array' (cases |> Seq.map (_.Name >> node)) ]
                    |> withDescription (if explained.IsEmpty then None else Some(String.concat "\n" explained))
                    |> withDescription (describeMember t)
              Read =
                fun path element ->
                    match tryCase element with
                    | Some case -> Ok values[case.Tag]
                    | None -> mismatch path $"one of {names}" element
              Absent = None }
        | _ ->
            let shapes =
                [| for case in cases do
                       let fields = fieldShapes parents caseFieldName (case.GetFields())

                       if fields |> Array.exists (fun (name, _, _) -> name = "case") then
                           unsupported t "a field may not be called 'case', which holds the name of the union case."

                       case, fields, FSharpValue.PreComputeUnionConstructor case |]

            { Schema =
                fun () ->
                    object' [ "anyOf",
                              array' [ for case, fields, _ in shapes do
                                           objectSchema (Some case.Name) fields |> withDescription (about case) ] ]
                    |> withDescription (describeMember t)
              Read =
                fun path element ->
                    if element.ValueKind <> JsonValueKind.Object then
                        mismatch path "an object" element
                    else
                        match tryProperty "case" element with
                        | None -> Error [ $"{path}.case: missing, expected one of {names}" ]
                        | Some tag ->
                            match tryCase tag with
                            | None -> mismatch $"{path}.case" $"one of {names}" tag
                            | Some case ->
                                let _, fields, make = shapes[case.Tag]
                                let readable = fields |> Array.map (fun (name, shape, _) -> name, shape)
                                readFields path element readable |> Result.map make
              Absent = None }

    /// Providers want an object at the root, so anything else is put into its `value` property.
    let private rootOf t =
        let shape = shapeOf [] t
        let isObject =
            match shape.Schema()["type"] with
            | :? JsonValue as kind -> kind.GetValue<string>() = "object"
            | _ -> false

        if isObject then
            shape
        else
            { shape with
                Schema = fun () -> objectSchema None [| "value", shape, None |]
                Read =
                    fun path element ->
                        let wrapped =
                            if element.ValueKind = JsonValueKind.Object && element.GetPropertyCount() = 1 then
                                tryProperty "value" element
                            else
                                None

                        match wrapped with
                        | Some value -> shape.Read $"{path}.value" value
                        | None -> shape.Read path element }

    let private roots = ConcurrentDictionary<Type, Shape>()
    let private root<'T> = roots.GetOrAdd(typeof<'T>, rootOf)

    /// The JSON Schema of a type, within what the structured outputs of large providers accept: every property
    /// is required, no extra ones are allowed, `anyOf` stands for unions. Fails on types it cannot describe.
    let schema<'T> () : JsonObject = root<'T>.Schema()

    let private fenced = Regex(@"```[\w-]*[ \t]*\n(.*?)\n?[ \t]*```", RegexOptions.Singleline)

    /// Every balanced {...} or [...] that is not inside another one.
    let private balanced (text: string) =
        let found = ResizeArray<string>()

        /// The position after the bracket that closes the one at `start`, or None when nothing closes it.
        let closing start =
            let mutable depth = 0
            let mutable inString = false
            let mutable i = start
            let mutable stop = None

            while stop.IsNone && i < text.Length do
                match text[i] with
                | '\\' when inString -> i <- i + 1
                | '"' -> inString <- not inString
                | '{'
                | '[' when not inString -> depth <- depth + 1
                | '}'
                | ']' when not inString ->
                    depth <- depth - 1

                    if depth = 0 then
                        stop <- Some(i + 1)
                | _ -> ()

                i <- i + 1

            stop

        // Prose may contain brackets nobody closes. Each costs a scan to the end, so their number is limited.
        let mutable unclosed = 0
        let mutable at = text.IndexOfAny [| '{'; '[' |]

        while at >= 0 && unclosed < 50 do
            let next =
                match closing at with
                | Some stop ->
                    found.Add(text.Substring(at, stop - at))
                    stop
                | None ->
                    unclosed <- unclosed + 1
                    at + 1

            at <- text.IndexOfAny([| '{'; '[' |], next)

        List.ofSeq found

    /// Reads a model's reply. JSON may be surrounded by prose or reasoning or sit in a code block; when there are
    /// several candidates the last suitable one wins. The errors name the exact place: `$.items[2].price: missing`.
    let parse<'T> (reply: string) : Result<'T, string list> =
        let shape = root<'T>
        let options = JsonDocumentOptions(AllowTrailingCommas = true, CommentHandling = JsonCommentHandling.Skip)

        let attempt (candidate: string) =
            try
                use document = JsonDocument.Parse(candidate, options)
                Some(shape.Read "$" document.RootElement |> Result.map unbox<'T>)
            with :? JsonException ->
                None

        let attempts =
            seq {
                reply.Trim()
                yield! [ for m in fenced.Matches reply -> m.Groups[1].Value ] |> List.rev
                yield! balanced reply |> List.rev
            }
            |> Seq.choose attempt
            |> Seq.cache

        attempts
        |> Seq.tryFind Result.isOk
        |> Option.orElseWith (fun () -> Seq.tryHead attempts)
        |> Option.defaultValue (Error [ "$: no complete JSON found in the reply" ])
