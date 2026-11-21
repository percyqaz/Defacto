open System
open System.Diagnostics
open System.IO
open Microsoft.Build.Construction
open Fantomas.Core
open Ignore
open Defacto
open Defacto.Code

let check_file (file: string) : Async<Result<Message list, string * string>> =
    async {
        let messages = ResizeArray<Message>()

        let! source_text = Async.AwaitTask(File.ReadAllTextAsync(file))
        let! source_text_fixed = SyntaxTreeFormatting.find_and_apply_fixes(source_text)
        let! ast_array = CodeFormatter.ParseOakAsync(false, source_text_fixed)
        let! formatted = CodeFormatter.FormatOakAsync(fst ast_array.[0], Config.FantomasConfig)

        if source_text <> formatted then
            messages.Add(
                {
                    Id = DF0001
                    FilePath = file
                    Location = None
                    Message = DF0001.Message
                }
            )

        messages.AddRange(SyntaxTreeChecks.find_warnings(fst ast_array.[0]) |> Seq.map _.ToMessage(file))
        messages.AddRange(RegexChecks.find_matches(file, source_text))
        messages.AddRange(BannedSymbolChecks.find_matches(file, source_text))
        messages.AddRange(StructureChecks.find_issues(file, source_text))

        return messages |> Seq.sortBy _.Location |> List.ofSeq
    }
    |> Async.Catch
    |> Async.map(
        function
        | Choice1Of2 messages -> Ok messages
        | Choice2Of2 err -> Error(file, err.Message)
    )

let format_file (file: string) : Async<string * Result<bool, string>> =

    let format_source_code_async (source_text: string) : Async<string> =
        async {
            let! source_text_fixed = SyntaxTreeFormatting.find_and_apply_fixes(source_text)
            let! ast_array = CodeFormatter.ParseOakAsync(false, source_text_fixed)
            return! CodeFormatter.FormatOakAsync(fst ast_array.[0], Config.FantomasConfig)
        }

    async {
        let! source_text = Async.AwaitTask(File.ReadAllTextAsync(file))
        let! formatted = format_source_code_async(source_text)

        if source_text <> formatted then
            do! Async.AwaitTask(File.WriteAllTextAsync(file, formatted))
            return true
        else
            return false
    }
    |> Async.Catch
    |> Async.map(
        function
        | Choice1Of2 needs_format -> file, Ok needs_format
        | Choice2Of2 err -> file, Error err.Message
    )

let walk_tree_specific_file (target: string) : string option =
    let mutable current_path = Path.GetFullPath(".")

    while current_path <> null && not(File.Exists(Path.Combine(current_path, target))) do
        current_path <- Path.GetDirectoryName(current_path)

    if current_path = null then None else Some(Path.Combine(current_path, target))

let walk_tree_specific_folder (target: string) : string option =
    let mutable current_path = Path.GetFullPath(".")

    while current_path <> null && not(Directory.Exists(Path.Combine(current_path, target))) do
        current_path <- Path.GetDirectoryName(current_path)

    if current_path = null then None else Some(current_path)

type FileMode =
    | GitChanges
    | Default

let get_files (mode: FileMode) : string array =

    let get_ignore_list () : Ignore =
        match walk_tree_specific_file(".fantomasignore") with
        | Some ignore_file ->
            let lines = File.ReadAllLines(ignore_file)
            Array.fold<string, Ignore> _.Add (Ignore()) lines
        | None -> Ignore()

    // todo: does ignore list even work if not done from root directory ?
    let ignore = get_ignore_list()
    let cwd = Directory.GetCurrentDirectory()

    let git_files () =

        match walk_tree_specific_folder(".git") with
        | None -> [||]
        | Some path_to_repo ->

            let start_info =
                ProcessStartInfo(
                    "git",
                    "status --ignore-submodules --no-renames --porcelain",
                    RedirectStandardOutput = true,
                    WorkingDirectory = path_to_repo
                )

            let proc = Process.Start(start_info)
            let output = proc.StandardOutput.ReadToEnd()
            proc.WaitForExit()

            output.Split('\n', StringSplitOptions.RemoveEmptyEntries)
            |> Array.filter(fun s -> s.Length > 3 && s.[0] <> 'D' && s.[1] <> 'D') // filter out deleted
            |> Array.map _.Trim('\r').Substring(3).Trim()
            |> Array.map(fun p -> Path.Combine(path_to_repo, p))
            |> Array.filter(fun path -> Path.GetExtension(path).ToLower() = ".fs")
            |> Array.filter(fun path ->
                let relative = Path.GetRelativePath(cwd, path).Replace("\\", "/")
                not(ignore.IsIgnored(relative))
            )


    let get_all_files () =
        Directory.GetFiles(cwd, "*.fs", SearchOption.AllDirectories)
        |> Array.filter(fun path ->
            let relative = Path.GetRelativePath(cwd, path).Replace("\\", "/")
            not(ignore.IsIgnored(relative))
        )

    match mode with
    | Default -> get_all_files()
    | GitChanges -> git_files()

let check_files (mode: FileMode) : Result<unit, unit> =
    let files = get_files(mode)

    let check_results =
        files |> Array.map(check_file) |> Async.Parallel |> Async.RunSynchronously

    let mutable any_warnings = false

    for result in check_results do
        match result with
        | Ok messages ->
            for message in messages do
                printfn "%O" message
                any_warnings <- true
        | Error(file, reason) ->
            printfn "%s: DF0000: Error while checking formatting! %s" file reason
            any_warnings <- true

    if any_warnings then Error() else Ok()

let format_files (mode: FileMode) : Result<unit, unit> =
    let files = get_files(mode)

    let format_results =
        files |> Array.map(format_file) |> Async.Parallel |> Async.RunSynchronously

    let mutable formatted = 0
    let mutable unchanged = 0
    let mutable errors = 0

    for file, result in format_results do
        match result with
        | Ok true -> formatted <- formatted + 1
        | Ok false -> unchanged <- unchanged + 1
        | Error reason ->
            printfn "%s: DF0000: Error while formatting! %s" file reason
            errors <- errors + 1

    printfn "%i files formatted. %i files unchanged." formatted unchanged
    if errors <> 0 then Error() else Ok()

let write_config () : unit =

    let inline get_config_directory () : string option =
        match walk_tree_specific_file(".fantomasignore") with
        | Some ignore_file -> Some(Path.GetDirectoryName(ignore_file))
        | None -> None

    match get_config_directory() with
    | None -> printfn "Could not detect where to write config!"
    | Some location ->
        let editorconfig_path = Path.Combine(location, ".editorconfig")
        let fantomasignore_path = Path.Combine(location, ".fantomasignore")

        File.WriteAllText(editorconfig_path, Config.GetText(".editorconfig"))

        if not(File.Exists(fantomasignore_path)) then
            File.WriteAllLines(fantomasignore_path, [| "**/bin"; "**/obj" |])

let file_structure (path: string, args: string array) : Result<unit, unit> =
    let get_ctx () =
        if File.Exists(path) && Path.GetExtension(path).ToLower() = ".fs" then

            let mutable current_path = Path.GetDirectoryName(path)
            let mutable fsproj_path = None

            while current_path <> null && fsproj_path = None do
                let fsproj_candidates = Directory.GetFiles(current_path, "*.fsproj")

                if fsproj_candidates.Length > 0 then
                    fsproj_path <- Some fsproj_candidates.[0]

                current_path <- Path.GetDirectoryName(current_path)

            match fsproj_path with
            | None ->
                printfn "Can't detect containing .fsproj"
                Error()
            | Some fsproj_path ->

            let fsproj = ProjectRootElement.Open(fsproj_path)

            let relative_path =
                Path.GetRelativePath(Path.GetDirectoryName(fsproj_path), path).Replace('/', '\\')

            match fsproj.Items |> Seq.tryFind(fun element -> element.Include = relative_path) with
            | None ->
                printfn "Can't find '%s' within '%s'" relative_path fsproj_path
                Error()
            | Some item ->
                let source_file = File.ReadAllText(path) |> SourceFile.Parse
                Ok(fsproj, item, source_file)
        else
            printfn "File doesn't exist or isn't F#"
            Error()

    match get_ctx() with
    | Error() -> Error()
    | Ok(fsproj, item, source_file) ->

        if args.Length > 1 && args.[0] = "-x" then
            let name = args.[1]

            let new_include_path =
                Path.Combine(Path.GetDirectoryName(item.Include), name + ".fs").Replace('/', '\\')

            let original, extracted = source_file.Extract(Set.ofSeq(Seq.skip 1 args))

            File.WriteAllText(path, original.ToString())
            File.WriteAllText(Path.Combine(Path.GetDirectoryName(path), name + ".fs"), extracted.ToString())

            item.Parent.InsertBeforeChild(fsproj.CreateItemElement("Compile", new_include_path), item)
            fsproj.Save()

        printfn "%s" (source_file.Definitions |> Seq.map _.NameAndType |> String.concat "\n")
        Ok()

[<EntryPoint>]
let main (argv: string array) : int =
    let arg = if argv.Length > 0 then argv.[0] else ""

    let file_mode =
        if argv.Length > 1 && argv.[1] = "--git" then GitChanges else Default

    match arg with
    | "check" ->
        match check_files(file_mode) with
        | Ok() -> 0
        | Error() -> 1
    | "format" ->
        match format_files(file_mode) with
        | Ok() -> 0
        | Error() -> 1
    | "init" ->
        write_config()
        0
    | "file" when argv.Length > 1 ->
        match file_structure(Path.GetFullPath(argv.[1]), Array.skip 2 argv) with
        | Ok() -> 0
        | Error() -> 1
    | _ ->
        printfn "usage: defacto <init | check [--git] | format [--git] | file <path> [-x [Name]]>"
        0
