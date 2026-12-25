open System
//open System.Collections.Generic
open System.IO

module Problem =
    let waypoints = "roygbv"
    let examples = ["obbvb"; "roygbv"; "vbgyor"; "vvvvvv"]
    let answers = [16; 11; 30; 35]

    let file = File.ReadAllText "2026/input-01.txt"

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)

    module Part1 =
        let arr =
            waypoints.ToCharArray()
            |> Array.indexed
            |> Array.map (fun (f,s) -> (s,f))

        let charmap =
            Map.ofArray arr

        let distance curChar nextChar =
            failwith "Not implemented"

        let solve (path: string) =
            path
            |> (fun s -> s.Split("\n", StringSplitOptions.RemoveEmptyEntries))

