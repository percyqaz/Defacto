namespace Defacto.Code

open System
open System.Text

type DefinitionType =
    | Module of string
    | Type of string
    | Other

type Definition =
    {
        Lines: string array
        Type: DefinitionType
    }

    override this.ToString() : string =
        let sb = StringBuilder()

        for line in this.Lines do
            sb.AppendLine(line) |> ignore

        sb.ToString()

    member this.Name =
        match this.Type with
        | Module name -> name
        | Type name -> name
        | Other -> this.Lines.[0]

    member this.NameAndType =
        match this.Type with
        | Module name -> $"module {name}"
        | Type name -> $"type {name}"
        | Other -> this.Lines.[0]

type SourceFile =
    {
        NamespaceOrModule: string option
        Open: string array
        Definitions: Definition array
    }

    override this.ToString() : string =
        let sb = StringBuilder()

        match this.NamespaceOrModule with
        | Some line -> sb.AppendLine(line).AppendLine("") |> ignore
        | None -> ()

        if this.Open.Length > 0 then
            for line in this.Open do
                sb.AppendLine("open " + line) |> ignore

            sb.AppendLine("") |> ignore

        for d in this.Definitions do
            sb.Append(d.ToString()) |> ignore

        sb.ToString()

    member this.Extract(names: Set<string>) : SourceFile * SourceFile =
        { this with Definitions = this.Definitions |> Array.filter(fun d -> not(names.Contains(d.Name))) },
        { this with Definitions = this.Definitions |> Array.filter(fun d -> names.Contains(d.Name)) }

    static member Parse(text: string) : SourceFile =
        let lines = text.Replace("\r", "").Split('\n')

        let mutable line_n = 0

        let mutable namespace_or_module = None

        let detect_namespace_or_module () =
            if lines.Length > 0 then
                if lines.[0].StartsWith("namespace ") || lines.[0].StartsWith("module ") then
                    namespace_or_module <- Some(lines.[0].Trim())
                    line_n <- 1

        detect_namespace_or_module()

        let opens = ResizeArray<string>()
        let definitions = ResizeArray<Definition>()

        let mutable current_indent = 32767
        let mutable start_of_definition = -1
        let mutable d_type = Other

        let finish_definition () =
            if start_of_definition > 0 then
                let d_lines =
                    Array.skip start_of_definition lines |> Array.take(line_n - start_of_definition)

                definitions.Add({ Lines = d_lines; Type = d_type })

            start_of_definition <- line_n
            d_type <- Other

        let extract_definition_name (name: string) =
            let mutable name = name.Split("=", StringSplitOptions.TrimEntries).[0]

            name <-
                name.Split()
                |> Array.except([ "rec"; "public"; "private"; "internal"; "protected"; "static"; "abstract" ])
                |> Array.filter(fun maybe_attr -> not(maybe_attr.StartsWith("[<")))
                |> Array.tryHead
                |> Option.defaultValue name

            if name.Contains('(') then
                name <- name.Substring(0, name.IndexOf('('))

            if name.Contains('<') then
                name <- name.Substring(0, name.IndexOf('<'))

            name

        while line_n < lines.Length do
            let line = lines.[line_n].TrimEnd()

            if line.StartsWith("open ") then
                opens.Add(line.Substring("open ".Length).Trim())
            elif line <> "" then
                let line_content = line.TrimStart()
                let indent = line.Length - line_content.Length

                if indent < current_indent then
                    finish_definition()

                    if line_content.StartsWith("[<") || line_content.StartsWith("//") then
                        current_indent <- indent
                    elif line_content.StartsWith("module ") then
                        d_type <- Module(extract_definition_name(line_content.Substring("module ".Length)))
                        current_indent <- indent + 1
                    elif line_content.StartsWith("type ") then
                        d_type <- Type(extract_definition_name(line_content.Substring("type ".Length)))
                        current_indent <- indent + 1
                    elif line_content.StartsWith("and ") then
                        d_type <- Type(extract_definition_name(line_content.Substring("and ".Length)))
                        current_indent <- indent + 1
                    else
                        current_indent <- indent + 1

                elif indent = current_indent && d_type = Other then

                    if line_content.StartsWith("module ") then
                        d_type <- Module(extract_definition_name(line_content.Substring("module ".Length)))
                        current_indent <- indent + 1
                    elif line_content.StartsWith("type ") then
                        d_type <- Type(extract_definition_name(line_content.Substring("type ".Length)))
                        current_indent <- indent + 1
                    elif line_content.StartsWith("and ") then
                        d_type <- Type(extract_definition_name(line_content.Substring("and ".Length)))
                        current_indent <- indent + 1

            line_n <- line_n + 1

        finish_definition()

        { NamespaceOrModule = namespace_or_module; Open = opens.ToArray(); Definitions = definitions.ToArray() }
