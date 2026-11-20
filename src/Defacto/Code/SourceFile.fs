namespace Defacto.Code

type ModuleDefinition = { Name: string; Lines: string array }

type TypeDefinition = { Name: string; Lines: string array }

type OtherDefinition = { Lines: string array }

type SourceDefinition =
    | Module of ModuleDefinition
    | Type of TypeDefinition
    | Other of OtherDefinition

type SourceFile =
    {
        NamespaceOrModule: string option
        Open: string array
        Definitions: SourceDefinition array
    }

    static member Parse(text: string) : SourceFile =
        let lines = text.Split('\n')

        let mutable line_n = 0

        let mutable namespace_or_module = None

        let detect_namespace_or_module () =
            if lines.Length > 0 then
                if lines.[0].StartsWith("namespace ") || lines.[0].StartsWith("module ") then
                    namespace_or_module <- Some(lines.[0].Trim())
                    line_n <- 1

        detect_namespace_or_module()

        let opens = ResizeArray<string>()
        let definitions = ResizeArray<SourceDefinition>()

        let mutable current_indent = 0
        let mutable start_of_definition = -1

        let finish_definition () =
            if start_of_definition > 0 then
                let d_lines =
                    Array.skip start_of_definition lines |> Array.take(line_n - start_of_definition)

                definitions.Add(Other { Lines = d_lines })

            start_of_definition <- line_n

        while line_n < lines.Length do
            let line = lines.[line_n].TrimEnd()

            if line.StartsWith("open ") then
                opens.Add(line.Substring("open ".Length).Trim())
            elif line <> "" then
                let line_content = line.TrimStart()
                let indent = line_content.Length - line.Length

                if indent <= current_indent then
                    finish_definition()

            line_n <- line_n + 1

        { NamespaceOrModule = namespace_or_module; Open = opens.ToArray(); Definitions = definitions.ToArray() }
