namespace FNatural

open System.Collections.Generic

type Prediction<'Label> = { Label: 'Label; Confidence: float }

type Decision<'Label> =
    | Sure of 'Label
    /// All labels, most likely first: a good hint for the model or the person who decides instead.
    | Unsure of Prediction<'Label> list

/// A trained text classifier. Labels can be of any type; a union of cases is the natural choice.
type Classifier<'Label> =
    private
        { Labels: 'Label[]
          Priors: float[]
          /// For every known term: its log-probability under each label.
          Terms: Dictionary<string, float[]> }

/// Naive Bayes over words and word pairs. It trains in milliseconds and answers for free, so it can take
/// the easy majority of texts and leave the rest to a language model.
[<RequireQualifiedAccess>]
module Classifier =

    let private features text =
        let terms = Terms.ofText text
        Array.append terms (terms |> Array.pairwise |> Array.map (fun (a, b) -> a + " " + b))

    let private trainOn (examples: ('Label * string[])[]) : Classifier<'Label> =
        let byLabel = examples |> Array.groupBy fst
        let vocabulary = HashSet(examples |> Seq.collect snd)
        let terms = Dictionary<string, float[]>()

        for term in vocabulary do
            terms[term] <- Array.zeroCreate byLabel.Length

        byLabel
        |> Array.iteri (fun i (_, group) ->
            let counts = group |> Seq.collect snd |> Seq.countBy id |> dict
            let total = float (Seq.sum counts.Values + vocabulary.Count)

            for term in vocabulary do
                let count =
                    match counts.TryGetValue term with
                    | true, count -> count
                    | _ -> 0

                terms[term][i] <- log (float (count + 1) / total))

        { Labels = Array.map fst byLabel
          Priors = byLabel |> Array.map (fun (_, group) -> log (float group.Length / float examples.Length))
          Terms = terms }

    let private rankFeatures (classifier: Classifier<'Label>) features =
        let scores = Array.copy classifier.Priors

        for feature in features do
            match classifier.Terms.TryGetValue feature with
            | true, weights -> weights |> Array.iteri (fun i w -> scores[i] <- scores[i] + w)
            | _ -> ()

        let best = Array.max scores
        let odds = scores |> Array.map (fun s -> exp (s - best))
        let total = Array.sum odds

        Array.map2 (fun label o -> { Label = label; Confidence = o / total }) classifier.Labels odds
        |> Array.sortByDescending _.Confidence
        |> Array.toList

    let private prepare examples =
        let examples = examples |> Seq.map (fun (label, text) -> label, features text) |> Seq.toArray

        if examples.Length = 0 then
            invalidArg (nameof examples) "At least one example is needed."

        examples

    let train (examples: ('Label * string) seq) : Classifier<'Label> = trainOn (prepare examples)

    /// All labels, most likely first. Confidences add up to one, but are often too optimistic:
    /// compare them with a `cutoff` instead of reading them as probabilities.
    let rank (classifier: Classifier<'Label>) (text: string) = rankFeatures classifier (features text)

    /// The lowest confidence at which answers reach the wanted accuracy, measured by cross-validation on
    /// the examples. `None` when no confidence does: then the classifier should not decide on its own.
    let cutoff (accuracy: float) (examples: ('Label * string) seq) : float option =
        let folds = 5

        // Deal the examples of each label out evenly, so that every fold has seen every label.
        let dealt =
            prepare examples
            |> Array.groupBy fst
            |> Array.collect snd
            |> Array.mapi (fun i example -> i % folds, example)

        let outcomes =
            [ for fold in 0 .. folds - 1 do
                  let held, rest = dealt |> Array.partition (fst >> (=) fold)

                  if rest.Length > 0 then
                      let classifier = trainOn (Array.map snd rest)

                      for _, (label, features) in held do
                          let best = List.head (rankFeatures classifier features)
                          best.Confidence, best.Label = label ]

        outcomes
        |> List.map fst
        |> List.distinct
        |> List.sort
        |> List.tryFind (fun confidence ->
            let answered = outcomes |> List.filter (fun (c, _) -> c >= confidence)
            let right = answered |> List.filter snd
            float right.Length >= accuracy * float answered.Length)

    let decide (cutoff: float) (classifier: Classifier<'Label>) (text: string) : Decision<'Label> =
        match rank classifier text with
        | best :: _ when best.Confidence >= cutoff -> Sure best.Label
        | ranked -> Unsure ranked
