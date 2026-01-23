open System
open System.IO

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

    let parse (input: string) =
        input
            .Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries)
            |> Array.map _.Split(' ', StringSplitOptions.RemoveEmptyEntries)

    let solve1 (input: string) =
        input
        |> parse


Problem.example
|> Problem.solve1
|> printfn "Example Solution 1: %A"

