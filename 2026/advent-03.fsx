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
        let examples = [
            """
            #...#
            .....
            .....
            .....
            #...#
            """;
            """
            .#...
            ....#
            .....
            #....
            ...#.
            """;
            """
            ..#..
            .....
            #...#
            .....
            ..#..
            """;
            """
            ....#..
            .......
            #......
            .......
            ......#
            .......
            ..#....
            """;
            """
            #..#..#
            .......
            .......
            #..#..#
            .......
            .......
            #..#..#
            """;
            """
            ..#....
            ....#..
            .#....#
            ...#...
            #....#.
            ..#....
            ....#..
            """;
            """
            #.###
            .##.#
            ##.##
            .#.#.
            .##.#
            """;
            """
            #######
            #######
            #######
            #######
            #######
            #######
            #######
            """
        ]

        let answers = [ 1; 1; 1; 1; 6; 6; 5; 196 ]

        let findAllTrees (grid: char list list) =
            let rows = grid |> List.length
            let cols = rows
            seq {
                for r in 0 .. rows - 1 do
                    for c in 0 .. cols - 1 do
                        if grid[r][c] = '#' then
                            yield (r, c)
            }

        let inline difference (r1, c1) (r2, c2) =
            r1 - r2, c1 - c2

        let inline rotate90 (r, c) =
            -c, r

        let inline add (r1, c1) (r2, c2) =
            r1 + r2, c1 + c2

        let inline divBy4 x = x / 4

        // https://chatgpt.com/share/6b36eb7e-b71c-83e8-8670-8e6d5034726b - #5. Algorithm B
        let findSquaresB (grid: char list list) =
            let rows = grid |> List.length
            let cols = rows
            let isInside (r, c) =
                r >= 0 && r < rows && c >= 0 && c < cols

            let allTrees = findAllTrees grid |> Set.ofSeq
            allTrees
            |> Seq.allPairs allTrees                // pair each tree with every other tree
            |> Seq.filter (fun (a, b) -> a <> b)    // remove pairs where both elements are the same
            |> Seq.map (fun (a, b) ->
                seq {
                    let u = difference a b
                    let v = rotate90 u
                    let c = add b v
                    let d = add a v
                    let sq = seq { a; b; c; d }
                    if sq |> Seq.forall isInside then
                        yield sq
                })
            |> Seq.collect id
            |> Seq.filter (fun sq ->
                sq |> Seq.forall (fun (r, c) -> grid[r][c] = '#')
            )
            |> Seq.length
            |> divBy4

        // https://chatgpt.com/share/6b36eb7e-b71c-83e8-8670-8e6d5034726b - #6. Algorithm C
        // 3-4x faster than Alogithm B, one-quarter (1/4) of the Gen0 objects (7 vs 26)
        let findSquaresC (grid: char list list) =
            let rows = grid |> List.length
            let cols = rows
            let isInside (r, c) =
                r >= 0 && r < rows && c >= 0 && c < cols

            let allTrees = findAllTrees grid |> Set.ofSeq
            [
                for a in allTrees do
                    for b in allTrees do

                        let dr, dc = difference b a
                        if dr >= 0 && dc > 0 then
                            let v = (dc, -dr)
                            let c = add b v
                            let d = add a v
                            let sq = seq { a; b; c; d }
                            if sq |> Seq.forall isInside then
                                if sq |> Seq.forall (fun (r, c) -> grid[r][c] = '#') then
                                    yield sq
            ]
            |> List.length

        let solve (input: string) =
            let grid =  input
                            .Trim()
                            .Split("\n", StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
                        |> Array.toList
                        |> List.map (fun s -> s.ToCharArray() |> Array.toList)

            // findSquaresB grid
            findSquaresC grid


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
