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

module Example =

    let definition_1 = 1
    
    let definition_2 = 2

[<AutoOpen>]
module ExampleTwo =
    
    let definition_a = "a"
    let definition_b = "b"

let loose_code(input: string option): Output =
    {
        Value = input.Value
    }
"""

    [<Test>]
    let Parse_Test () =
        let parse = SourceFile.Parse(file_text.TrimStart())

        Assert.That(Some "namespace Prelude.Common" = parse.NamespaceOrModule)
        Assert.That(6 = parse.Open.Length)

        for d in parse.Definitions do
            printfn "%A" d
