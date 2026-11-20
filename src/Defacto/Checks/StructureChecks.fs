namespace Defacto

open System.IO
open Defacto.Code

module StructureChecks =

    let find_issues (file_path: string, source_text: string) : Message seq =

        let file_name = Path.GetFileNameWithoutExtension(file_path)
        let source_file = SourceFile.Parse(source_text)

        let mutable name_match = source_file.NamespaceOrModule.IsNone
        let names_found = ResizeArray<string>()

        for definition in source_file.Definitions do
            match definition.Type with
            | Other -> ()
            | Module name ->
                names_found.Add(name)

                if name = file_name || name + "s" = file_name || name + "es" = file_name then
                    name_match <- true
            | Type name ->
                names_found.Add(name)

                if name = file_name || name + "s" = file_name || name + "es" = file_name then
                    name_match <- true

        let comma = ", "

        seq {
            if not name_match then
                yield
                    {
                        Id = DF0007
                        FilePath = file_path
                        Location = None
                        Message = $"Found: {String.concat comma names_found}. None of these match the name of the file"
                    }
        }
