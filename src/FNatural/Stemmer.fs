namespace FNatural

open System

/// Snowball stemmers: https://snowballstem.org/algorithms/.
/// Both take a lowercase word; the tests replay the official Snowball vocabularies.
[<RequireQualifiedAccess>]
module internal Stemmer =

    let private longestSuffix (suffixes: string[]) (word: string) =
        suffixes
        |> Array.filter (fun s -> word.EndsWith(s, StringComparison.Ordinal))
        |> Array.sortByDescending String.length
        |> Array.tryHead

    let private drop count (word: string) = word.Substring(0, word.Length - count)

    let private swap (suffix: string) replacement word = drop suffix.Length word + replacement

    /// The position after the first `isVowel` character followed by a non-vowel, or the word's length.
    let private afterVowelConsonant isVowel (word: string) from =
        let find predicate start =
            Seq.tryFind (fun i -> predicate word[i]) (seq { start .. word.Length - 1 })

        find isVowel from
        |> Option.bind (fun v -> find (isVowel >> not) (v + 1))
        |> Option.map ((+) 1)
        |> Option.defaultValue word.Length

    module English =

        let private isVowel c = "aeiouy".Contains(c: char)

        let private exceptions =
            Map [ "skis", "ski"; "skies", "sky"; "idly", "idl"; "gently", "gentl"; "ugly", "ugli"
                  "early", "earli"; "only", "onli"; "singly", "singl"; "sky", "sky"; "news", "news"
                  "howe", "howe"; "atlas", "atlas"; "cosmos", "cosmos"; "bias", "bias"; "andes", "andes" ]

        let private irregularPrefixes =
            [ "gener"; "commun"; "arsen"; "past"; "univers"; "later"; "emerg"; "organ"; "inter" ]

        let private endsWithShortSyllable (w: string) =
            let n = w.Length

            (n >= 3 && not (isVowel w[n - 1] || "wxY".Contains w[n - 1]) && isVowel w[n - 2] && not (isVowel w[n - 3]))
            || (n = 2 && not (isVowel w[1]) && isVowel w[0])
            || w.EndsWith("past", StringComparison.Ordinal)

        /// Marks consonant y's as Y, so that they do not count as vowels.
        let private markY (word: string) =
            let chars = word.ToCharArray()

            for i in 0 .. chars.Length - 1 do
                if chars[i] = 'y' && (i = 0 || isVowel chars[i - 1]) then
                    chars[i] <- 'Y'

            String chars

        let private step1a (w: string) =
            let w =
                match longestSuffix [| "'"; "'s"; "'s'" |] w with
                | Some s -> drop s.Length w
                | None -> w

            match longestSuffix [| "sses"; "ied"; "ies"; "s"; "us"; "ss" |] w with
            | Some "sses" -> drop 2 w
            | Some("ied" | "ies") -> if w.Length > 4 then drop 2 w else drop 1 w
            | Some "s" when w.Length > 2 && Seq.exists isVowel (w.Substring(0, w.Length - 2)) -> drop 1 w
            | _ -> w

        let private step1b p1 (w: string) =
            let removeEnding (ending: string) =
                let stem = drop ending.Length w

                if not (Seq.exists isVowel stem) then
                    w
                else
                    match longestSuffix [| "at"; "bl"; "iz" |] stem with
                    | Some _ -> stem + "e"
                    | None ->
                        let n = stem.Length

                        if n >= 2 && stem[n - 1] = stem[n - 2] && "bdfgmnprt".Contains stem[n - 1] then
                            if n = 3 && "aeo".Contains stem[0] then stem else drop 1 stem
                        elif n = p1 && endsWithShortSyllable stem then
                            stem + "e"
                        else
                            stem

            match longestSuffix [| "eed"; "eedly"; "ed"; "edly"; "ing"; "ingly" |] w with
            | Some("eed" | "eedly" as s) ->
                let stem = drop s.Length w

                if stem.Length < p1 || List.contains stem [ "proc"; "exc"; "succ" ] then
                    w
                else
                    stem + "ee"
            | Some "ing" when w.Length = 5 && w[1] = 'y' && not (isVowel w[0]) -> w.Substring(0, 1) + "ie"
            | Some "ing" when List.contains (drop 3 w) [ "inn"; "out"; "cann"; "herr"; "earr"; "even" ] -> w
            | Some s -> removeEnding s
            | None -> w

        let private step1c (w: string) =
            let n = w.Length

            if n > 2 && (w[n - 1] = 'y' || w[n - 1] = 'Y') && not (isVowel w[n - 2]) then
                drop 1 w + "i"
            else
                w

        let private step2 =
            [| "tional", "tion"; "enci", "ence"; "anci", "ance"; "abli", "able"; "entli", "ent"; "izer", "ize"
               "ization", "ize"; "ational", "ate"; "ation", "ate"; "ator", "ate"; "alism", "al"; "aliti", "al"
               "alli", "al"; "fulness", "ful"; "ousli", "ous"; "ousness", "ous"; "iveness", "ive"; "iviti", "ive"
               "biliti", "ble"; "bli", "ble"; "ogist", "og"; "ogi", "og"; "fulli", "ful"; "lessli", "less"; "li", "" |]

        let private step3 =
            [| "tional", "tion"; "ational", "ate"; "alize", "al"; "icate", "ic"; "iciti", "ic"; "ical", "ic"
               "ful", ""; "ness", ""; "ative", "" |]

        let private step4 =
            [| "al"; "ance"; "ence"; "er"; "ic"; "able"; "ible"; "ant"; "ement"; "ment"; "ent"; "ism"; "ate"
               "iti"; "ous"; "ive"; "ize"; "ion" |]

        /// Replaces the longest listed suffix when it starts at or after `region` and `allowed` agrees.
        let private replaceIn region (rules: (string * string)[]) allowed (w: string) =
            match longestSuffix (Array.map fst rules) w with
            | Some s when w.Length - s.Length >= region && allowed s (drop s.Length w) ->
                swap s (rules |> Array.find (fst >> (=) s) |> snd) w
            | _ -> w

        let private step5 p1 p2 (w: string) =
            let stem = if w = "" then w else drop 1 w

            if w.EndsWith 'e' && (stem.Length >= p2 || (stem.Length >= p1 && not (endsWithShortSyllable stem))) then
                stem
            elif w.EndsWith("ll", StringComparison.Ordinal) && stem.Length >= p2 then
                stem
            else
                w

        let stem (word: string) =
            match exceptions.TryFind word with
            | Some known -> known
            | None when word.Length < 3 -> word
            | None ->
                let word = markY (if word[0] = '\'' then word.Substring 1 else word)

                let p1 =
                    irregularPrefixes
                    |> List.tryFind (fun prefix -> word.StartsWith(prefix, StringComparison.Ordinal))
                    |> Option.map String.length
                    |> Option.defaultWith (fun () -> afterVowelConsonant isVowel word 0)

                let p2 = afterVowelConsonant isVowel word p1

                let step2Allows suffix (rest: string) =
                    match suffix with
                    | "ogi" -> rest.EndsWith 'l'
                    | "li" -> rest <> "" && "cdeghkmnrt".Contains rest[rest.Length - 1]
                    | _ -> true

                let step3Allows suffix (rest: string) = suffix <> "ative" || rest.Length >= p2

                let step4Allows suffix (rest: string) =
                    suffix <> "ion" || rest.EndsWith 's' || rest.EndsWith 't'

                word
                |> step1a
                |> step1b p1
                |> step1c
                |> replaceIn p1 step2 step2Allows
                |> replaceIn p1 step3 step3Allows
                |> replaceIn p2 (step4 |> Array.map (fun s -> s, "")) step4Allows
                |> step5 p1 p2
                |> _.Replace('Y', 'y')

    module Russian =

        let private isVowel c = "аеиоуыэюя".Contains(c: char)

        // The first group counts only after а or я, which itself stays in the word.
        let private gerundAfterA = [| "в"; "вши"; "вшись" |]
        let private gerund = [| "ив"; "ивши"; "ившись"; "ыв"; "ывши"; "ывшись" |]

        let private adjective =
            [| "ее"; "ие"; "ые"; "ое"; "ими"; "ыми"; "ей"; "ий"; "ый"; "ой"; "ем"; "им"; "ым"; "ом"; "его"; "ого"
               "ему"; "ому"; "их"; "ых"; "ую"; "юю"; "ая"; "яя"; "ою"; "ею" |]

        let private participleAfterA = [| "ем"; "нн"; "вш"; "ющ"; "щ" |]
        let private participle = [| "ивш"; "ывш"; "ующ" |]
        let private reflexive = [| "ся"; "сь" |]

        let private verbAfterA =
            [| "ла"; "на"; "ете"; "йте"; "ли"; "й"; "л"; "ем"; "н"; "ло"; "но"; "ет"; "ют"; "ны"; "ть"; "ешь"; "нно" |]

        let private verb =
            [| "ила"; "ыла"; "ена"; "ейте"; "уйте"; "ите"; "или"; "ыли"; "ей"; "уй"; "ил"; "ыл"; "им"; "ым"; "ен"
               "ило"; "ыло"; "ено"; "ят"; "ует"; "уют"; "ит"; "ыт"; "ены"; "ить"; "ыть"; "ишь"; "ую"; "ю" |]

        let private noun =
            [| "а"; "ев"; "ов"; "ие"; "ье"; "е"; "иями"; "ями"; "ами"; "еи"; "ии"; "и"; "ией"; "ей"; "ой"; "ий"; "й"
               "иям"; "ям"; "ием"; "ем"; "ам"; "ом"; "о"; "у"; "ах"; "иях"; "ях"; "ы"; "ь"; "ию"; "ью"; "ю"; "ия"
               "ья"; "я" |]

        let private remove afterA always (rv: string) =
            match longestSuffix (Array.append afterA always) rv with
            | Some s when Array.contains s always -> Some(drop s.Length rv)
            | Some s ->
                let rest = drop s.Length rv
                if rest.EndsWith 'а' || rest.EndsWith 'я' then Some rest else None
            | None -> None

        let private orKeep f rv = f rv |> Option.defaultValue rv

        let private adjectival rv =
            remove [||] adjective rv |> Option.map (orKeep (remove participleAfterA participle))

        let private inflection rv =
            match remove gerundAfterA gerund rv with
            | Some rest -> rest
            | None ->
                let rv = orKeep (remove [||] reflexive) rv

                adjectival rv
                |> Option.orElseWith (fun () -> remove verbAfterA verb rv)
                |> Option.orElseWith (fun () -> remove [||] noun rv)
                |> Option.defaultValue rv

        let private tidyUp (rv: string) =
            match longestSuffix [| "ейш"; "ейше"; "н"; "ь" |] rv with
            | Some "ь" -> drop 1 rv
            | Some "н" -> if rv.EndsWith("нн", StringComparison.Ordinal) then drop 1 rv else rv
            | Some s ->
                let rest = drop s.Length rv
                if rest.EndsWith("нн", StringComparison.Ordinal) then drop 1 rest else rest
            | None -> rv

        let stem (word: string) =
            let word = word.Replace('ё', 'е')

            match Seq.tryFindIndex isVowel word with
            | None -> word
            | Some i ->
                let head = word.Substring(0, i + 1)
                let p2 = afterVowelConsonant isVowel word (min word.Length (afterVowelConsonant isVowel word 0))

                let derivational (rv: string) =
                    match longestSuffix [| "ост"; "ость" |] rv with
                    | Some s when head.Length + rv.Length - s.Length >= p2 -> drop s.Length rv
                    | _ -> rv

                let rest =
                    word.Substring(i + 1)
                    |> inflection
                    |> fun rv -> if rv.EndsWith 'и' then drop 1 rv else rv
                    |> derivational
                    |> tidyUp

                head + rest
