namespace FNatural

open System

/// Words reduced to what search and classification compare: lowercase, stemmed, without filler.
[<RequireQualifiedAccess>]
module Terms =

    // Negations are deliberately absent: "не работает" and "работает" must differ.
    let private stopWords =
        let split (s: string) = s.Split([| ' '; '\n' |], StringSplitOptions.RemoveEmptyEntries)

        Set.ofArray (
            split
                "a an the and or but if because as until while of at by for with about against between into through
                 during before after above below to from up down in out on off over under again further then once here
                 there when where why how all any both each few more most other some such only own same so than too very
                 can will just should now is am are was were be been being it its this that these those i you he she we
                 they me him her us them my your his our their do does did have has had what which who whom would could"
            |> Array.append (
                split
                    "и в во что он на я с со как а то все она так его но да ты к у же вы за бы по ее мне было вот от меня
                     еще о из ему теперь когда даже ну вдруг ли если уже или быть был него до вас нибудь опять уж вам ведь
                     там потом себя ей может они тут где есть надо ней для мы тебя их чем была сам чтоб будто чего раз тоже
                     себе под будет ж тогда кто этот того потому этого какой совсем ним здесь этом почти мой тем чтобы нее
                     сейчас были куда зачем всех при об хоть над тот через эти нас про всего них какая разве эту моя
                     впрочем свою этой перед иногда чуть том это эта наш ваш который которая которые которое также"
            )
        )

    let private isCyrillic c = c >= '\u0400' && c <= '\u04FF'

    /// Stems one word, picking English or Russian by its script; other scripts are only lowercased.
    let stem (word: string) =
        let word = word.ToLowerInvariant().Replace('’', '\'')

        if Seq.exists isCyrillic word then
            Stemmer.Russian.stem word
        elif Seq.forall (fun c -> Char.IsAsciiLetter c || c = '\'') word then
            Stemmer.English.stem word
        else
            word

    /// The meaningful terms of a text, in order and with repetitions. Languages may be mixed freely.
    let ofText (text: string) : string[] =
        [| for word in Text.words text do
               let lower = word.Text.ToLowerInvariant().Replace('ё', 'е')

               if not (stopWords.Contains lower) then
                   stem lower |]

    /// Share of terms two texts have in common, from 0 to 1 (Jaccard index).
    let overlap (a: string) (b: string) =
        let a, b = Set(ofText a), Set(ofText b)
        let all = (Set.union a b).Count
        if all = 0 then 0.0 else float (Set.intersect a b).Count / float all

/// Pattern matching on meaning-bearing words.
[<AutoOpen>]
module Patterns =

    /// Matches when the text contains every term of the phrase, in any grammatical form and order:
    /// `match ticket with Mentions "refund" -> ... | Mentions "отменить заказ" -> ...`
    [<return: Struct>]
    let (|Mentions|_|) (phrase: string) (text: string) =
        let wanted = Set(Terms.ofText phrase)

        if not wanted.IsEmpty && wanted.IsSubsetOf(Set(Terms.ofText text)) then
            ValueSome()
        else
            ValueNone
