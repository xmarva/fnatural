namespace FNatural

open System
open System.Globalization

/// Tokens of a language model. A unit of measure, so a budget cannot be confused with a length in characters.
[<Measure>]
type token

/// Any way of counting tokens: the built-in estimate, a local tokenizer, or a provider's counting endpoint.
type TokenCounter = string -> int<token>

[<RequireQualifiedAccess>]
module Tokens =

    /// A fast estimate that needs no vocabulary files. Good for sizing chunks and context;
    /// for billing or hard limits pass the counter of the model you use.
    let estimate: TokenCounter =
        fun text ->
            // Thousandths of a token per character, by kind of character.
            let weight (c: char) =
                if Char.IsAsciiLetter c then 0
                elif c = '\n' then 500
                elif Char.IsWhiteSpace c then 0
                elif Char.IsAsciiDigit c then 400
                elif c < '\u0080' then 800
                else
                    match Char.GetUnicodeCategory c with
                    | UnicodeCategory.OtherLetter -> 1000
                    | UnicodeCategory.LowercaseLetter
                    | UnicodeCategory.UppercaseLetter -> 0
                    | _ -> 1000

            // Alphabetic words cost one token plus something for every further group of letters.
            let wordCost latin length =
                if latin then 1000 + max 0 (length - 6) * 170 else 1000 + max 0 (length - 4) * 260

            let mutable total = 0L
            let mutable length = 0
            let mutable latin = true

            let endWord () =
                if length > 0 then
                    total <- total + int64 (wordCost latin length)
                    length <- 0
                    latin <- true

            for c in text do
                if Char.IsLower c || Char.IsUpper c then
                    length <- length + 1
                    latin <- latin && Char.IsAscii c
                else
                    endWord ()
                    total <- total + int64 (weight c)

            endWord ()
            int ((total + 999L) / 1000L) * 1<token>
