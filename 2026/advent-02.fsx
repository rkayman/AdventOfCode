open System
//open System.Collections.Generic
open System.IO

module Problem =
    let waypoints = "roygbv"
    let arr =
        waypoints.ToCharArray()
        |> Array.indexed
        |> Array.map (fun (f,s) -> (s,f))

    let charmap =
        Map.ofArray arr

    let examples = ["obbvb"; "roygbv"; "vbgyor"; "vvvvvv"]
    let answers = [16L; 11L; 30L; 35L]

    let file = File.ReadAllText "2026/input-02.txt"

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)

    module Part1 =
        let distance (curChar, nextChar) =
            let curOpt = charmap |> Map.tryFind curChar
            let nextOpt = charmap |> Map.tryFind nextChar
            match curOpt, nextOpt with
            | Some cur, Some next ->
                match next - cur |> int64 with
                | diff when diff = 0 -> int64 waypoints.Length
                | diff when diff > 0 -> diff
                | diff -> int64 waypoints.Length + diff
            | _ -> failwithf "Invalid characters in path: %A, %A" curChar nextChar

        let solve (path: string) =
            ("r" + path)
                .Split("\n", StringSplitOptions.RemoveEmptyEntries)
            |> Array.head
            |> Array.ofSeq
            |> Array.pairwise
            |> Array.sumBy distance

    module Part2 =
        let examples = [ "rybryb"; "vrvbvg"; "groovyyoyo"; "roygbvroygbvroygbv" ]
        let answers = [ 32L; 33L; 55L; 103L ]

        let distance curChar nextChar =
            let curOpt = charmap |> Map.tryFind curChar
            let nextOpt = charmap |> Map.tryFind nextChar
            match curOpt, nextOpt with
            | Some cur, Some next ->
                match next - cur |> int64 with
                | diff when diff = 0 -> int64 waypoints.Length
                | diff when diff > 0 -> diff
                | diff -> int64 waypoints.Length + diff
            | _ -> failwithf "Invalid characters in path: %A, %A" curChar nextChar

        let sortByDistance xs =
            let rec loop acc remaining =
                match remaining with
                | [] -> acc |> List.rev
                | ch::xs' ->
                    let cur = acc |> List.head
                    if ch = cur then
                        loop (ch::acc) xs'
                    else
                        let rem' = xs' |> List.sortByDescending (distance ch)
                        loop (ch::acc) rem'

            let remaining = xs |> List.sortByDescending (distance 'r')
            loop ['r'] remaining

        let solve (path: string) =
            // Implement Part 2 solution here
            path.Split("\n", StringSplitOptions.RemoveEmptyEntries)
            |> Array.head
            |> List.ofSeq
            |> sortByDistance
            |> List.pairwise
            |> List.sumBy (fun (a, b) -> distance a b)

// Part 1 Examples
Problem.examples
|> List.map Problem.Part1.solve
|> List.zip Problem.answers
|> List.map (fun (result, answer) -> result = answer)
|> List.forall id

// Part 1 Given File
Problem.file
|> Problem.Part1.solve
// answer: 3895L

// Part 2 Examples
Problem.Part2.examples
|> List.map Problem.Part2.solve
|> List.zip Problem.Part2.answers
|> List.map (fun (result, answer) -> result = answer)
|> List.forall id

// Part 2 Given File
Problem.file
|> Problem.Part2.solve
// answer: 6337L
