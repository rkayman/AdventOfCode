open System
//open System.Collections.Generic
open System.IO

module Problem =
    let example = """
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
"""

    let file = File.ReadAllText "2026/input-01.txt"

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)

// Part 1
Problem.example
//Problem.file
|> (fun s -> s.Split("\n", StringSplitOptions.RemoveEmptyEntries))
|> Array.map int
|> Array.countBy id
|> Array.sortByDescending snd
|> Array.take 3
|> Array.map fst
|> Array.reduce (*)
// Example answer: 186276
// Part 1 answer: 273992372

// Part 2
Problem.example
|> (fun s -> s.Split("\n", StringSplitOptions.RemoveEmptyEntries))
|> Array.map int
|> Array.countBy id
|> Array.sortBy snd
|> Array.take 3
|> Array.map fst
|> Array.reduce (*)
// Example answer: 193050
// Part 2 answer: 100606968
