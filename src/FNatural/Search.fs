namespace FNatural

open System
open System.Collections.Generic

type Hit<'T> = { Item: 'T; Score: float }

/// An in-memory full-text index. Build it once and query it from any thread.
type Index<'T> =
    private
        { Items: 'T[]
          Lengths: float[]
          AverageLength: float
          /// For every term: the items that contain it, and how many times.
          Postings: Dictionary<string, struct (int * int)[]> }

/// Search that needs no server: by words, by vectors, or both at once.
[<RequireQualifiedAccess>]
module Search =

    let private top limit hits =
        hits |> Seq.sortByDescending _.Score |> Seq.truncate limit |> Seq.toList

    /// Indexes items by the terms of their text, so any grammatical form of a word finds the others.
    let index (text: 'T -> string) (items: 'T seq) : Index<'T> =
        let items = Seq.toArray items
        let terms = items |> Array.Parallel.map (text >> Terms.ofText)
        let postings = Dictionary<string, ResizeArray<struct (int * int)>>()

        terms
        |> Array.iteri (fun i terms ->
            for term, count in Array.countBy id terms do
                match postings.TryGetValue term with
                | true, list -> list.Add(struct (i, count))
                | _ -> postings[term] <- ResizeArray [ struct (i, count) ])

        let lengths = terms |> Array.map (Array.length >> float)

        { Items = items
          Lengths = lengths
          AverageLength = if lengths.Length = 0 then 0.0 else Array.average lengths
          Postings = Dictionary(postings |> Seq.map (fun p -> KeyValuePair(p.Key, p.Value.ToArray()))) }

    /// Ranks by BM25: rare words weigh more, long items get no advantage. Items without a match are left out.
    let find (limit: int) (query: string) (index: Index<'T>) : Hit<'T> list =
        let k1, b = 1.2, 0.75
        let total = float index.Items.Length
        let scores = Array.zeroCreate<float> index.Items.Length

        for term in Array.distinct (Terms.ofText query) do
            match index.Postings.TryGetValue term with
            | true, postings ->
                let found = float postings.Length
                let rarity = log (1.0 + (total - found + 0.5) / (found + 0.5))

                for struct (i, count) in postings do
                    let tf = float count
                    let damping = k1 * (1.0 - b + b * index.Lengths[i] / index.AverageLength)
                    let score = rarity * tf * (k1 + 1.0) / (tf + damping)
                    scores[i] <- scores[i] + score
            | _ -> ()

        Seq.map2 (fun item score -> { Item = item; Score = score }) index.Items scores
        |> Seq.filter (fun hit -> hit.Score > 0.0)
        |> top limit

    /// Cosine similarity of two embeddings, from -1 to 1; 0 when either is all zeros.
    let similarity (a: float32[]) (b: float32[]) =
        if a.Length <> b.Length then
            invalidArg (nameof b) $"Embeddings have different sizes: {a.Length} and {b.Length}."

        let mutable dot = 0.0
        let mutable normA = 0.0
        let mutable normB = 0.0

        for i in 0 .. a.Length - 1 do
            let x, y = float a[i], float b[i]
            dot <- dot + x * y
            normA <- normA + x * x
            normB <- normB + y * y

        if normA = 0.0 || normB = 0.0 then 0.0 else dot / sqrt (normA * normB)

    /// Ranks items by the similarity of their embeddings to the query's.
    let nearest (limit: int) (query: float32[]) (items: ('T * float32[]) seq) : Hit<'T> list =
        items
        |> Seq.map (fun (item, vector) -> { Item = item; Score = similarity query vector })
        |> top limit

    /// Merges rankings whose scores cannot be compared, such as words and vectors, by reciprocal rank:
    /// what several rankings place high comes first.
    let fuse (limit: int) (rankings: Hit<'T> list seq) : Hit<'T> list =
        rankings
        |> Seq.collect (List.mapi (fun rank hit -> hit.Item, 1.0 / float (60 + rank + 1)))
        |> Seq.groupBy fst
        |> Seq.map (fun (item, scores) -> { Item = item; Score = Seq.sumBy snd scores })
        |> top limit
