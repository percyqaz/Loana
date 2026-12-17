open System
open System.IO
open Loana.Data
open Loana.Language
open Loana.Tools

let data_path =
    Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), ".loana")
    |> File.ReadAllLines
    |> Array.head

let state = LoanaState.Create(data_path)

printfn "Loaded state, %i entries" state.Words.Entries.Count

let find_words_that_are_suffixes_of_others () : (string * string seq) list =
    let root = SuffixTree()

    let nouns = ResizeArray<string>()

    for entry in state.Words.Entries do
        match entry.Item with
        | WordlistItem.Noun n ->
            let ident =
                AsciiIdentifier.from_deutsch(n.Deutsch.ToLower()) + "_" + n.Guts.Gender.ToString()

            root.Add(ident)
            nouns.Add(ident)
        | _ -> ()

    [
        for word in nouns do
            match root.Find(word) with
            | Some node ->
                let descendants = node.Descendants()

                if descendants.Count > 0 then
                    yield word, descendants
            | None -> ()
    ]

for stem, exts in find_words_that_are_suffixes_of_others() do
    printfn "%s: %s" stem (String.concat ", " exts)
