namespace Defacto.Code

type ModuleDefinition =
    {
        Name: string
        Lines: string array
    }
    
type TypeDefinition =
    {
        Name: string
        Lines: string array
    }
    
type OtherDefinition =
    {
        Lines: string array
    }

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