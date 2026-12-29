open System
//open System.Collections.Generic
open System.IO

module Problem =
    let file = File.ReadAllText "2026/input-03.txt"

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)

    module Part1 =
        let examples = [
            """
            #...#
            .....
            .....
            .....
            #...#
            """;
            """
            .#..#
            .....
            .....
            .#..#
            .....
            """;
            """
            .....
            .....
            .##..
            .##..
            .....
            """;
            """
            #.###
            .##.#
            ##.##
            .#.#.
            .##.#
            """;
            """
            #..#
            .##.
            .##.
            #..#
            """;
            """
            #...#
            .....
            ..#.#
            .....
            #.#.#
            """;
            """
            #...#..
            .......
            ..#...#
            .......
            #...#..
            .......
            ..#...#
            """;
            """
            .##..
            .##.#
            .....
            #.##.
            ..##.
            """;
            """
            #.#.#
            .....
            #.#.#
            .....
            #.#.#
            """;
            """
            #####
            #####
            #####
            #####
            #####
            """
        ]

        let answers = [ 1; 1; 1; 1; 2; 2; 2; 2; 5; 30 ]

        let findSquares (grid: char list list) =
            let rows = grid |> List.length
            let cols = rows
            seq {
                for r in 0 .. rows - 2 do   // iterate over all rows except the last one
                    for c in 0 .. cols - 1 do
                        if grid[r][c] = '#' then
                            yield (r, c)
            }
            |> Seq.map (fun (r, c) ->
                seq {
                    let z = min r c
                    for offset in 1 .. rows - z - 1 do
                        let sq = seq { (r, c); (r + offset, c); (r, c + offset); (r + offset, c + offset) }
                        if sq |> Seq.forall (fun (r, c) -> r < rows && c < cols) then
                            yield sq
                })
            |> Seq.collect id
            |> Seq.filter (fun sq ->
                sq |> Seq.forall (fun (r, c) -> grid[r][c] = '#')
            )
            |> Seq.length

        let solve (input: string) =
            let grid =  input
                            .Trim()
                            .Split("\n", StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
                        |> Array.toList
                        |> List.map (fun s -> s.ToCharArray() |> Array.toList)

            findSquares grid

    module Part2 =
        let examples = [ ]

        let answers = [ ]

        let solve (input: string) =
            // Implement Part 2 solution here
            input.Split("\n", StringSplitOptions.RemoveEmptyEntries)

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
// answer: 6337L
