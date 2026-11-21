namespace Defacto

open System.Reflection
open System.IO
open Fantomas.Core

type Config =

    static member GetStream(name: string) : Stream =
        Assembly.GetExecutingAssembly().GetManifestResourceStream("Defacto.Config." + name)

    static member GetText(name: string) : string =
        use s = Config.GetStream(name)
        use tr = new StreamReader(s)
        tr.ReadToEnd()

    static member val FantomasConfig: FormatConfig =
        { FormatConfig.Default with
            SpaceBeforeUppercaseInvocation = false
            SpaceBeforeLowercaseInvocation = false
            MaxIfThenElseShortWidth = 120
            MaxInfixOperatorExpression = 120
            KeepMaxNumberOfBlankLines = 3
            MultilineBracketStyle = Aligned
            NewlineBetweenTypeDefinitionAndMembers = true
            MultiLineLambdaClosingNewline = true
            ExperimentalKeepIndentInBranch = true
            MaxRecordNumberOfItems = 3
            RecordMultilineFormatter = NumberOfItems
        }
