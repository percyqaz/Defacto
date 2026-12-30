namespace Defacto

open System.IO
open Defacto.Code

module StructureChecks =

    let find_issues (file_path: string, source_text: string) : Message seq =

        let file_name = Path.GetFileNameWithoutExtension(file_path)
        let source_file = SourceFile.Parse(source_text)

        let mutable name_match = source_file.NamespaceOrModule.IsNone
        let mutable main_definition_size = 0
        let mutable next_biggest_definition = 0
        let names_found = ResizeArray<string>()

        for definition in source_file.Definitions do
            match definition.Type with
            | Other -> ()
            | Module name
            | Type name ->
                names_found.Add(name)

                if name = file_name || name + "s" = file_name || name + "es" = file_name then
                    name_match <- true
                    main_definition_size <- main_definition_size + definition.Lines.Length
                else
                    next_biggest_definition <- max next_biggest_definition definition.Lines.Length

        let duplicates = Seq.distinct names_found |> Seq.length <> names_found.Count
        let comma = ", "

        seq {
            if not name_match then
                yield
                    {
                        Id = DF0007
                        FilePath = file_path
                        Location = None
                        Message = $"File name mismatch: {String.concat comma names_found}."
                    }

            if duplicates then
                yield
                    {
                        Id = DF0007
                        FilePath = file_path
                        Location = None
                        Message = $"Duplicate type/module: {String.concat comma names_found}."
                    }
        }
