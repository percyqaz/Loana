namespace Loana.Tools

open System.Collections.Generic

type SuffixTree() =
    let children = Dictionary<char, SuffixTree>()
    member _.Children = children
    member val Word: string option = None with get, set

    member this.Add(word: string) : unit =
        let mutable node = this

        for i = word.Length - 1 downto 0 do
            let c = word.[i]

            match node.Children.TryGetValue(c) with
            | true, child -> node <- child
            | false, _ ->
                let child = SuffixTree()
                node.Children.Add(c, child)
                node <- child

        node.Word <- Some word

    member this.Find(word: string) : SuffixTree option =
        let mutable node = this
        let mutable found = true
        let mutable i = word.Length - 1

        while found && i >= 0 do
            match node.Children.TryGetValue(word.[i]) with
            | true, child -> node <- child
            | false, _ -> found <- false

            i <- i - 1

        if found then Some node else None

    member this.Descendants() : ResizeArray<string> =

        let found = ResizeArray<string>()
        let stack = Stack<SuffixTree>()

        for child in this.Children.Values do
            stack.Push(child)

        while stack.Count > 0 do
            let node = stack.Pop()

            match node.Word with
            | Some word -> found.Add(word)
            | None -> ()

            for child in node.Children.Values do
                stack.Push(child)

        found
