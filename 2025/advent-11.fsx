open System
open System.IO
open System.Linq

module Problem =
    let example = """
aaa: you hhh
you: bbb ccc
bbb: ddd eee
ccc: ddd eee fff
ddd: ggg
eee: out
fff: out
ggg: out
hhh: ccc fff iii
iii: out
"""

    let file = File.ReadAllText "2025/input-11.txt"

    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)
    
    type Connection =
        | Device of string
        | Out

    [<RequireQualifiedAccess>]
    module Connection =
        open StringExtensions
        let init (s: string) =
            if s == "out" then Out else Device s
        
    type Device = string * Connection list
    
    [<RequireQualifiedAccess>]
    module Device =
        let init name connections: Device =
            name, connections |> Seq.map Connection.init |> Seq.toList
    
    let parse (input: string) =
        input
            .Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries)
            |> Array.map _.Split(' ', StringSplitOptions.RemoveEmptyEntries)
            |> Array.map (fun parts -> (parts[0].TrimEnd(':'), parts[1..]) ||> Device.init)
            |> readOnlyDict

    
    
    let solve1 (input: string) =
        input
        |> parse


Problem.example
|> Problem.solve1
|> printfn "Example Solution 1: %A"

