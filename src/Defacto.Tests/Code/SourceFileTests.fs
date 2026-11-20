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

type internal Example<'T>(a: int, b: int) =
    let definition_1 = 1
    let definition_2 = 2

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
