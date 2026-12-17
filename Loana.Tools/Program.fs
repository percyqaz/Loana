open System
open System.IO
open System.Collections.Generic
open Loana.Data
open Loana.Language

let data_path =
    Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), ".loana")
    |> File.ReadAllLines
    |> Array.head

let state = LoanaState.Create(data_path)

printfn "Loaded state, %i entries" state.Words.Entries.Count
    
type Node() =
    let children = Dictionary<char, Node>()
    member _.Children = children
    member val Word: string option = None with get, set

let find_words_that_are_suffixes_of_others () : (string * string seq) list =
    // tree of reverse-order characters
    let root = Node()

    let add_word_to_tree(word: string) =
        let mutable node = root
        for i = word.Length - 1 downto 0 do
            let c = word.[i]
            match node.Children.TryGetValue c with
            | true, child -> node <- child
            | false, _ ->
                let child = Node()
                node.Children.Add(c, child)
                node <- child
        node.Word <- Some word

    let find_word_in_tree (word: string) =
        let mutable node = root
        let mutable found = true
        let mutable i = word.Length - 1

        while found && i >= 0 do
            match node.Children.TryGetValue word.[i] with
            | true, child -> node <- child
            | false, _ -> found <- false
            i <- i - 1

        if found then Some node else None

    let find_all_descendants (start: Node) =
        let found = ResizeArray<string>()
        let stack = Stack<Node>()

        for child in start.Children.Values do
            stack.Push child

        while stack.Count > 0 do
            let node = stack.Pop()
            match node.Word with
            | Some word -> found.Add word
            | None -> ()

            for child in node.Children.Values do
                stack.Push child

        found

    let nouns = ResizeArray<string>()
    
    for entry in state.Words.Entries do
        match entry.Item with
        | WordlistItem.Noun n ->
            let ident = AsciiIdentifier.from_deutsch(n.Deutsch.ToLower()) + "_" + n.Guts.Gender.ToString()
            add_word_to_tree(ident)
            nouns.Add(ident)
        | _ -> ()

    [
        for word in nouns do
            match find_word_in_tree word with
            | Some node ->
                let descendants = find_all_descendants node
                if descendants.Count > 0 then
                    yield word, descendants
            | None -> ()
    ]
    
for stem, exts in find_words_that_are_suffixes_of_others() do
    printfn "%s: %s" stem (String.concat ", " exts)