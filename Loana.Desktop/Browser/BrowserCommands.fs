namespace Loana.Desktop.Browser

open System
open System.Diagnostics
open System.IO
open System.Runtime.CompilerServices
open Loana.Data
open Loana.Desktop.CLI

type BrowserCommands =

    [<Extension>]
    static member Exit(state: BrowserState) : unit =
        if state.RightFocused then
            match state.RightPopup with
            | Search _
            | Errors _ -> state.RightPopup <- NoPopup
            | NoPopup ->
                match state.RightTab with
                | Wordlist _ -> state.RightTab <- Wordlists(WordlistGroupsTab.Create(state.Words))
                | Wordlists _ -> state.Running <- false
        else
            match state.LeftTab with
            | Wordlist _ -> state.LeftTab <- Wordlists(WordlistGroupsTab.Create(state.Words))
            | Wordlists _ -> state.Running <- false

    [<Extension>]
    static member Echo(state: BrowserState, text: string) : unit = state.UIContext.StatusLine <- text

    [<Extension>]
    static member Up(state: BrowserState) : unit =
        if state.RightFocused then
            match state.RightPopup with
            | Search tab -> tab.Up()
            | Errors tab -> tab.Up()
            | NoPopup ->
                match state.RightTab with
                | Wordlist tab -> tab.Up()
                | Wordlists tab -> tab.Up()
        else
            match state.LeftTab with
            | Wordlist tab -> tab.Up()
            | Wordlists tab -> tab.Up()

    [<Extension>]
    static member Down(state: BrowserState) : unit =
        if state.RightFocused then
            match state.RightPopup with
            | Search tab -> tab.Down()
            | Errors tab -> tab.Down()
            | NoPopup ->
                match state.RightTab with
                | Wordlist tab -> tab.Down()
                | Wordlists tab -> tab.Down()
        else
            match state.LeftTab with
            | Wordlist tab -> tab.Down()
            | Wordlists tab -> tab.Down()

    [<Extension>]
    static member Left(state: BrowserState) : unit = state.RightFocused <- false

    [<Extension>]
    static member Right(state: BrowserState) : unit = state.RightFocused <- true

    [<Extension>]
    static member MoveUp(state: BrowserState) : unit =
        if state.RightFocused then
            match state.RightPopup with
            | Search tab -> tab.MoveUp(state.Words)
            | Errors _ -> ()
            | NoPopup ->
                match state.RightTab with
                | Wordlist tab -> tab.MoveUp(state.Words)
                | Wordlists _ -> state.UIContext.StatusLine <- "Not supported"
        else
            match state.LeftTab with
            | Wordlist tab -> tab.MoveUp(state.Words)
            | Wordlists _ -> state.UIContext.StatusLine <- "Not supported"

        state.Refresh()

    [<Extension>]
    static member MoveDown(state: BrowserState) : unit =
        if state.RightFocused then
            match state.RightPopup with
            | Search tab -> tab.MoveDown(state.Words)
            | Errors _ -> ()
            | NoPopup ->
                match state.RightTab with
                | Wordlist tab -> tab.MoveDown(state.Words)
                | Wordlists _ -> state.UIContext.StatusLine <- "Not supported"
        else
            match state.LeftTab with
            | Wordlist tab -> tab.MoveDown(state.Words)
            | Wordlists _ -> state.UIContext.StatusLine <- "Not supported"

        state.Refresh()

    [<Extension>]
    static member MoveLeft(state: BrowserState) : unit =
        let last_in_wordlist (selection: WordlistGroupsSelection option) =
            match selection with
            | Some(WordlistGroupsSelection.Wordlist(_, wordlist)) ->
                state.Words.Entries |> Seq.where(fun x -> x.Source.WordlistName = wordlist) |> Seq.tryLast
            | _ -> None

        let left_target, left_type =
            match state.LeftTab with
            | Wordlist tab -> tab.Selected, "Wordlist"
            | Wordlists tab -> last_in_wordlist(tab.Selected), "Wordlists"

        let right_target, right_type =
            match state.RightPopup with
            | Search tab -> tab.Selected, "Search"
            | Errors _
            | NoPopup ->
                match state.RightTab with
                | Wordlist tab -> tab.Selected, "Wordlist"
                | Wordlists tab -> last_in_wordlist(tab.Selected), "Wordlists"

        match left_target, right_target with
        | Some left, Some right when not(left_type = "Wordlists" && right_type = "Wordlists") ->
            state.Words.MoveAfter(right, left)

            if state.RightFocused && right_type = "Wordlist" then
                state.Up()

            state.Refresh()
        | _ -> state.UIContext.StatusLine <- "Not supported"

    [<Extension>]
    static member MoveRight(state: BrowserState) : unit =
        let last_in_wordlist (selection: WordlistGroupsSelection option) =
            match selection with
            | Some(WordlistGroupsSelection.Wordlist(_, wordlist)) ->
                state.Words.Entries |> Seq.where(fun x -> x.Source.WordlistName = wordlist) |> Seq.tryLast
            | _ -> None

        let left_target, left_type =
            match state.LeftTab with
            | Wordlist tab -> tab.Selected, "Wordlist"
            | Wordlists tab -> last_in_wordlist(tab.Selected), "Wordlists"

        let right_target, right_type =
            match state.RightPopup with
            | Search tab -> tab.Selected, "Search"
            | Errors _
            | NoPopup ->
                match state.RightTab with
                | Wordlist tab -> tab.Selected, "Wordlist"
                | Wordlists tab -> last_in_wordlist(tab.Selected), "Wordlists"

        match left_target, right_target with
        | Some left, Some right when not(left_type = "Wordlists" && right_type = "Wordlists") ->
            state.Words.MoveAfter(left, right)

            if not state.RightFocused && left_type = "Wordlist" then
                state.Up()

            state.Refresh()
        | _ -> state.UIContext.StatusLine <- "Not supported"

    [<Extension>]
    static member Refresh(state: BrowserState) : unit =
        match state.RightPopup with
        | Search tab -> tab.Refresh(state.Words)
        | Errors tab -> tab.Refresh(state.Words)
        | NoPopup -> ()

        match state.RightTab with
        | Wordlists tab -> tab.Refresh(state.Words)
        | Wordlist tab -> tab.Refresh(state.Words)

        match state.LeftTab with
        | Wordlists tab -> tab.Refresh(state.Words)
        | Wordlist tab -> tab.Refresh(state.Words)

    [<Extension>]
    static member Select(state: BrowserState) : unit =
        let inline display_error (error: WordlistError) : unit =
            Console.Clear()
            Console.WriteLine(error.Reason.ForeColor(0xFF8888))
            Console.ReadKey(true) |> ignore

        if state.RightFocused then
            match state.RightPopup with
            | Search _ -> state.UIContext.StatusLine <- "Not supported"
            | Errors tab -> tab.Selected |> Option.iter(display_error)
            | NoPopup ->
                match state.RightTab with
                | Wordlist _ -> state.UIContext.StatusLine <- "Not supported"
                | Wordlists tab ->
                    match tab.Selected with
                    | Some(WordlistGroupsSelection.Wordlist(_, wordlist)) ->
                        state.RightTab <- Wordlist(WordlistTab.Create(wordlist, state.Words))
                    | _ -> ()
        else
            match state.LeftTab with
            | Wordlist _ -> state.UIContext.StatusLine <- "Not supported"
            | Wordlists tab ->
                match tab.Selected with
                | Some(WordlistGroupsSelection.Wordlist(_, wordlist)) ->
                    state.LeftTab <- Wordlist(WordlistTab.Create(wordlist, state.Words))
                | _ -> ()

        state.Refresh()

    [<Extension>]
    static member Search(state: BrowserState) : unit =
        state.RightFocused <- true

        match state.RightPopup with
        | Search tab -> tab.SearchFocused <- true
        | _ -> state.RightPopup <- Search(SearchTab.Create(state.Words))

    [<Extension>]
    static member Save(state: BrowserState) : unit =
        state.Words.WriteToDirectory(state.Data.Path)
        state.UIContext.StatusLine <- sprintf "Saved (%s)" (DateTime.Now.ToShortTimeString())

    [<Extension>]
    static member Delete(state: BrowserState) : unit =
        let delete_word (entry: WordlistEntry option) =
            match entry with
            | None -> ()
            | Some entry ->
                state.Words.RemoveEntry(entry)
                state.UIContext.StatusLine <- sprintf "Deleted '%O'" entry.Item

        let delete_selected_from_tab (tab: Tab) : unit =
            match tab with
            | Wordlist w ->
                delete_word(w.Selected)
                w.Down()
                state.Refresh()
            | Wordlists _ -> ()

        if state.RightFocused then
            match state.RightPopup with
            | Errors tab ->
                match tab.Selected with
                | Some error ->
                    state.Words.RemoveError(error)
                    tab.Down()
                    state.Refresh()
                | None -> ()
            | Search tab ->
                delete_word(tab.Selected)
                tab.Down()
                state.Refresh()
            | NoPopup -> delete_selected_from_tab(state.RightTab)
        else
            delete_selected_from_tab(state.LeftTab)

    [<Extension>]
    static member Reload(state: BrowserState) : unit =
        state.Data.Reload()
        state.Refresh()
        state.UIContext.StatusLine <- "Reloaded all wordlists!"

    [<Extension>]
    static member Edit(state: BrowserState) : unit =
        let inline target_for_entry (entry: WordlistEntry) : (string * int) option =
            let line_number =
                state.Words.Entries
                |> Seq.where(fun item -> item.Source.WordlistName = entry.Source.WordlistName)
                |> Seq.tryFindIndex((=) entry)
                |> Option.map(fun index -> index + 1)

            line_number |> Option.map(fun line -> entry.Source.WordlistName, line)

        let inline target_for_tab (tab: Tab) : (string * int) option =
            match tab with
            | Wordlist tab -> tab.Selected |> Option.bind target_for_entry
            | Wordlists tab ->
                match tab.Selected with
                | Some(WordlistGroupsSelection.Wordlist(_, wordlist)) -> Some(wordlist, 1)
                | _ -> None

        let inline error_target (error: WordlistError) =
            let entries_in_wordlist =
                state.Words.Entries
                |> Seq.where(fun entry -> entry.Source.WordlistName = error.WordlistName)
                |> Seq.length

            let earlier_errors_in_wordlist =
                state.Words.Errors
                |> Seq.where(fun earlier -> earlier.Line < error.Line && earlier.WordlistName = error.WordlistName)
                |> Seq.length

            error.WordlistName, entries_in_wordlist + earlier_errors_in_wordlist + 1

        let target =
            if state.RightFocused then
                match state.RightPopup with
                | Errors tab -> tab.Selected |> Option.map error_target
                | Search tab -> tab.Selected |> Option.bind target_for_entry
                | NoPopup -> target_for_tab(state.RightTab)
            else
                target_for_tab(state.LeftTab)

        let inline edit_with_vim (path: string, line_number: int) : unit =
            let start_info = ProcessStartInfo("vim")
            start_info.UseShellExecute <- false
            start_info.ArgumentList.Add($"+{line_number}")
            start_info.ArgumentList.Add(path)
            Console.Clear()
            use editor = Process.Start(start_info)
            editor.WaitForExit()

        match target with
        | Some(wordlist, line_number) ->
            state.Save()
            let path = Path.Combine(state.Data.Path, wordlist + ".wordlist")
            edit_with_vim(path, line_number)
            state.Reload()
        | None -> ()

    [<Extension>]
    static member Errors(state: BrowserState) : unit =
        state.RightFocused <- true
        state.RightPopup <- Errors(ErrorsTab.Create(state.Words))

    [<Extension>]
    static member DispatchCommand(state: BrowserState, command: string) : unit =
        let split =
            command.Split(' ', 2, StringSplitOptions.TrimEntries ||| StringSplitOptions.RemoveEmptyEntries)

        let command, args = split.[0], if split.Length > 1 then split.[1] else ""

        match command with
        | "exit"
        | "q" -> state.Exit()
        | "echo" -> state.Echo(args)
        | "up" -> state.Up()
        | "down" -> state.Down()
        | "left" -> state.Left()
        | "right" -> state.Right()
        | "move_up" -> state.MoveUp()
        | "move_down" -> state.MoveDown()
        | "move_left" -> state.MoveLeft()
        | "move_right" -> state.MoveRight()
        | "search" -> state.Search()
        | "select" -> state.Select()
        | "save" -> state.Save()
        | "delete" -> state.Delete()
        | "reload" -> state.Reload()
        | "edit" -> state.Edit()
        | "errors" -> state.Errors()
        | _ -> state.UIContext.StatusLine <- sprintf "Unrecognised command '%s'" command

    [<Extension>]
    static member DispatchMessage(state: BrowserState, message: string) : unit =
        if message.StartsWith(':') then
            state.DispatchCommand(message.Substring(1))
        else
            state.UIContext.StatusLine <- sprintf "Unrecognised message '%s'" message
