namespace FNatural

open System
open System.Collections.Generic
open System.Numerics
open System.Text.RegularExpressions

/// What to hide. `Check` confirms a match of the pattern, for example by a checksum.
type Rule =
    { Kind: string
      Pattern: Regex
      Check: string -> bool }

/// A text that is safe to send away, and what is needed to undo it.
type Redacted =
    { Text: string
      /// Placeholder -> original value. Keep it on your side.
      Secrets: Map<string, string> }

/// Replaces personal data and keys with placeholders such as `[EMAIL_1]`, and puts them back later.
/// Finds only what has a recognizable form; names and street addresses do not.
[<RequireQualifiedAccess>]
module Redact =

    let ruleWith check (kind: string) (pattern: string) =
        if not (Regex.IsMatch(kind, @"^\w+$")) then
            invalidArg (nameof kind) "A kind may contain only letters, digits and underscores."

        { Kind = kind.ToUpperInvariant()
          Pattern = Regex(pattern, RegexOptions.CultureInvariant)
          Check = check }

    let rule kind pattern = ruleWith (fun _ -> true) kind pattern

    let private digits (s: string) =
        [| for c in s do
               if Char.IsAsciiDigit c then
                   int c - int '0' |]

    let private luhn value =
        let sum =
            digits value
            |> Array.rev
            |> Array.mapi (fun i d -> if i % 2 = 0 then d elif d > 4 then d * 2 - 9 else d * 2)
            |> Array.sum

        sum % 10 = 0

    let private ibanChecksum (value: string) =
        let compact = value.Replace(" ", "")

        let number =
            compact.Substring 4 + compact.Substring(0, 4)
            |> String.collect (fun c -> if Char.IsAsciiDigit c then string c else string (int c - int 'A' + 10))

        BigInteger.Parse number % 97I = 1I

    let private snilsChecksum value =
        let d = digits value
        let sum = Seq.sum (Seq.init 9 (fun i -> d[i] * (9 - i)))
        sum % 101 % 100 = d[9] * 10 + d[10]

    let private innChecksum value =
        let d = digits value

        let control weights =
            (weights |> List.mapi (fun i w -> d[i] * w) |> List.sum) % 11 % 10

        if d.Length = 10 then
            control [ 2; 4; 10; 3; 5; 9; 4; 6; 8 ] = d[9]
        else
            control [ 7; 2; 4; 10; 3; 5; 9; 4; 6; 8 ] = d[10]
            && control [ 3; 7; 2; 4; 10; 3; 5; 9; 4; 6; 8 ] = d[11]

    /// API keys of popular services and JSON Web Tokens.
    let key =
        rule
            "KEY"
            @"(?<![\w-])(?:(?:sk|pk|rk)[-_][\w-]{16,}|gh[pousr]_\w{20,}|github_pat_\w{20,}|AKIA[0-9A-Z]{16}|xox[abeoprs]-[\w-]{10,}|AIza[\w-]{35}|eyJ[\w-]{8,}\.[\w-]{8,}\.[\w-]+)"

    let email = rule "EMAIL" @"(?<![\p{L}\p{N}._%+-])[\p{L}\p{N}._%+-]+@[\p{L}\p{N}-]+(?:\.[\p{L}\p{N}-]+)+"
    let iban = ruleWith ibanChecksum "IBAN" @"(?<!\w)[A-Z]{2}\d{2}(?: ?[A-Z0-9]{4}){2,7}(?: ?[A-Z0-9]{1,3})?(?!\w)"
    let card = ruleWith luhn "CARD" @"(?<!\d)\d(?:[ -]?\d){12,18}(?!\d)"

    /// International numbers with a plus, Russian and North American ones without.
    let phone =
        rule
            "PHONE"
            @"(?<![\w+])(?:\+\d(?:[ \u00A0().-]{0,2}\d){9,14}|[78][ \u00A0(-]{0,2}\d{3}[ \u00A0)-]{0,2}\d{3}[ \u00A0-]?\d{2}[ \u00A0-]?\d{2}|\(?\d{3}\)?[ \u00A0.-]\d{3}[.-]\d{4})(?!\w)"

    let ip =
        ruleWith (fun value -> value.Split '.' |> Array.forall (fun part -> int part < 256)) "IP" @"(?<![\w.])\d{1,3}(?:\.\d{1,3}){3}(?![\w]|\.\d)"

    /// Russian pension insurance number.
    let snils = ruleWith snilsChecksum "SNILS" @"(?<!\d)\d{3}-\d{3}-\d{3}[ -]\d{2}(?!\d)"

    /// Russian taxpayer number of a company or a person.
    let inn = ruleWith innChecksum "INN" @"(?<!\w)(?:\d{12}|\d{10})(?!\w)"

    /// Series and number of a Russian passport.
    let passport = rule "PASSPORT" @"(?<!\w)\d{2} ?\d{2} (?:№ ?)?\d{6}(?!\w)"

    /// All the rules above. When matches overlap, the rule listed first wins.
    let standard = [ key; email; iban; card; snils; phone; inn; passport; ip ]

    let private placeholder = Regex(@"\[\w+_\d+\]", RegexOptions.CultureInvariant)

    /// Hides values in several texts at once: the same value gets the same placeholder everywhere.
    let hideAll (rules: Rule list) (texts: string list) : string list * Map<string, string> =
        let placeholders = Dictionary<string, string>()
        let numbers = Dictionary<string, int>()
        // The texts may already contain something that looks like our placeholders.
        let occupied = HashSet(texts |> Seq.collect placeholder.Matches |> Seq.map _.Value)

        let rec newPlaceholder kind =
            let number =
                match numbers.TryGetValue kind with
                | true, last -> last + 1
                | _ -> 1

            numbers[kind] <- number
            let candidate = $"[{kind}_{number}]"
            if occupied.Contains candidate then newPlaceholder kind else candidate

        let hide (text: string) =
            let taken = ResizeArray<struct (string * Match)>()

            for rule in rules do
                for m in rule.Pattern.Matches text do
                    let isFree =
                        taken
                        |> Seq.forall (fun (struct (_, t)) -> m.Index >= t.Index + t.Length || t.Index >= m.Index + m.Length)

                    if m.Length > 0 && isFree && rule.Check m.Value then
                        taken.Add(struct (rule.Kind, m))

            let result = Text.StringBuilder()
            let mutable at = 0

            for struct (kind, m) in taken |> Seq.sortBy (fun (struct (_, m)) -> m.Index) do
                if not (placeholders.ContainsKey m.Value) then
                    placeholders[m.Value] <- newPlaceholder kind

                result.Append(text, at, m.Index - at).Append(placeholders[m.Value]) |> ignore
                at <- m.Index + m.Length

            result.Append(text, at, text.Length - at).ToString()

        let hidden = List.map hide texts
        hidden, Map(placeholders |> Seq.map (fun p -> p.Value, p.Key))

    let hide (rules: Rule list) (text: string) : Redacted =
        let hidden, secrets = hideAll rules [ text ]
        { Text = List.head hidden; Secrets = secrets }

    /// Puts the original values back, for example into the model's reply.
    let reveal (secrets: Map<string, string>) (text: string) =
        placeholder.Replace(text, fun m -> secrets |> Map.tryFind m.Value |> Option.defaultValue m.Value)
