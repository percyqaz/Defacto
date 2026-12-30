namespace Defacto.Tests.Code

open Defacto.Code
open NUnit.Framework

module SourceFileTests =

    let file_text =
        """
namespace Prelude.Common

open System
open System.Collections.Concurrent
open System.Collections.Generic
open Newtonsoft.Json
open Percyqaz.Common
open Prelude

type [<Struct>] internal Example<'T>(a: int, b: int) =
    let definition_1 = 1
    let definition_2 = 2

// this is a comment
[<AutoOpen>]
module rec ExampleTwo =
    
    let definition_a = "a"
    let definition_b = "b"

let loose_code(input: string option): Output =
    {
        Value = input.Value
    }
"""

    [<Test>]
    let Parse_Test () =

        let normalise (text: string) = text.Trim().Replace("\r", "")

        let parse = SourceFile.Parse(normalise(file_text))

        Assert.That(Some "namespace Prelude.Common" = parse.NamespaceOrModule)
        Assert.That(6 = parse.Open.Length)

        Assert.That(3 = parse.Definitions.Length)
        Assert.That(parse.Definitions.[0].Type, Is.EqualTo(Type "Example"))
        Assert.That(parse.Definitions.[1].Type, Is.EqualTo(Module "ExampleTwo"))
        Assert.That((Other = parse.Definitions.[2].Type))
        Assert.That(normalise(parse.ToString()), Is.EqualTo(normalise(file_text)))
        printfn "%O" parse

    [<Test>]
    let Extract_Test () =

        let normalise (text: string) = text.Trim().Replace("\r", "")

        let parse = SourceFile.Parse(normalise(file_text))

        let remaining, extracted = parse.Extract(Set.ofSeq [ "Example" ])

        Assert.That(Some "namespace Prelude.Common" = remaining.NamespaceOrModule)
        Assert.That(6 = remaining.Open.Length)

        Assert.That(Some "namespace Prelude.Common" = extracted.NamespaceOrModule)
        Assert.That(6 = extracted.Open.Length)

        Assert.That(1 = extracted.Definitions.Length)
        Assert.That(extracted.Definitions.[0].Type, Is.EqualTo(Type "Example"))

        Assert.That(2 = remaining.Definitions.Length)
        Assert.That(remaining.Definitions.[0].Type, Is.EqualTo(Module "ExampleTwo"))
        Assert.That((Other = remaining.Definitions.[1].Type))

        printfn "%O" remaining
        printfn "%O" extracted
