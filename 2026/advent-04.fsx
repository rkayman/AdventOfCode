open System
//open System.Collections.Generic
open System.IO

module Problem =
    let file = File.ReadAllText "2026/input-04.txt"

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)

    module Part1 =
        let examples = [
            """
            rgbrgbrgbr
            ?rv
            o??v???y
            ??bg?v??
            ??b?????
            ???
            """
        ]

        let answers = [ 3; 2; 5; 4; 1; 1 ]

        let solve (input: string) =
            let grid =  input
                            .Trim()
                            .Split("\n", StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
                        |> Array.toList
                        |> List.map (fun s -> s.ToCharArray() |> Array.toList)

            0

    module Part2 =
        let examples = [ ]

        let answers = [ ]

        let solve (input: string) =
            let grid =  input
                            .Trim()
                            .Split("\n", StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
                        |> Array.toList
                        |> List.map (fun s -> s.ToCharArray() |> Array.toList)

            0


// Part 1 Examples
Problem.Part1.examples
|> List.map Problem.Part1.solve
|> List.zip Problem.Part1.answers
|> List.map (fun (result, answer) -> result = answer)
|> List.forall id

// Part 1 Given File
Problem.file
|> Problem.Part1.solve
// answer: 281

// Part 2 Examples
Problem.Part2.examples
|> List.map Problem.Part2.solve
|> List.zip Problem.Part2.answers
|> List.map (fun (result, answer) -> result = answer)
|> List.forall id

// Part 2 Given File
Problem.file
|> Problem.Part2.solve
// answer: 944
