open System
open System.Collections.Generic
open System.IO

module Problem =
    let file = File.ReadAllText "2026/input-03.txt"

    let makeGrid (input: string) =
        input
            .Trim()
            .Split('\n', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

    let gridDimensions (grid: string[]) =
        let rows = grid.Length
        if rows = 0 then failwith "Grid must have at least one row"
        let cols = grid[0].Length
        if rows <> cols then failwith "Grid must be square"
        (rows, cols) |> ValueTuple.Create

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.OrdinalIgnoreCase)

    [<AutoOpen>]
    module HashSetExtensions =
        let inline ofSeq (col: seq<'T>) = HashSet<'T>(col)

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

        let findSquares (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid

            seq {
                for r in 0 .. rows - 2 do   // iterate over all rows except the last one
                    for c in 0 .. cols - 1 do
                        if grid[r][c] = '#' then
                            yield struct (r, c)
            }
            |> Seq.map (fun (struct (r, c)) ->
                seq {
                    let z = min r c
                    for offset in 1 .. rows - z - 1 do
                        let sq = seq {
                                    struct (r, c);
                                    struct (r + offset, c);
                                    struct (r, c + offset);
                                    struct (r + offset, c + offset)
                        }
                        if sq |> Seq.forall (fun struct (r, c) -> r < rows && c < cols) then
                            yield sq
                })
            |> Seq.collect id
            |> Seq.filter (fun sq ->
                sq |> Seq.forall (fun struct (r, c) -> grid[r][c] = '#')
            )
            |> Seq.length

        let findSquaresAlt (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid
            let isTree r c = grid[r][c] = '#'
            let isSquare r c offset =
                isTree r c
                && isTree (r + offset) c
                && isTree r (c + offset)
                && isTree (r + offset) (c + offset)

            seq {
                for r in 0 .. rows - 2 do
                    for c in 0 .. cols - 2 do
                        if isTree r c then

                            // Determine the maximum possible offset for a square starting at (r, c)
                            // Eliminate offsets that would go out of bounds of the grid
                            let maxOffset = min (rows - r - 1) (cols - c - 1)

                            for offset in 1 .. maxOffset do
                                if isSquare r c offset then
                                    yield 1
                }
            |> Seq.sum

        let solve (solver: string[] -> int) (input: string) =
            makeGrid input
            |> solver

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

        let findAllTrees (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid
            seq {
                for r in 0 .. rows - 1 do
                    for c in 0 .. cols - 1 do
                        if grid[r][c] = '#' then
                            yield struct (r, c)
            }

        let inline difference struct (r1, c1) struct (r2, c2) =
            struct (r1 - r2, c1 - c2)

        let inline rotate90 struct (r, c) =
            struct (-c, r)

        let inline add struct (r1, c1) struct (r2, c2) =
            struct (r1 + r2, c1 + c2)

        let inline divBy4 x = x / 4

        // https://chatgpt.com/share/6b36eb7e-b71c-83e8-8670-8e6d5034726b - #5. Algorithm B
        let findSquaresB (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid
            let isInside struct (r, c) =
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
                sq |> Seq.forall (fun struct (r, c) -> grid[r][c] = '#')
            )
            |> Seq.length
            |> divBy4

        // https://chatgpt.com/share/6b36eb7e-b71c-83e8-8670-8e6d5034726b - #6. Algorithm C
        // 3-4x faster than Alogithm B, one-quarter (1/4) of the Gen0 objects (7 vs 26)
        let findSquaresC (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid
            let isInside struct (r, c) =
                r >= 0 && r < rows && c >= 0 && c < cols

            let allTrees = findAllTrees grid |> Set.ofSeq
            [
                for a in allTrees do
                    for b in allTrees do

                        let struct (dr, dc) = difference b a
                        if dr >= 0 && dc > 0 then
                            let v = struct (dc, -dr)
                            let c = add b v
                            let d = add a v
                            let sq = seq { a; b; c; d }
                            if sq |> Seq.forall isInside then
                                if sq |> Seq.forall (fun struct (r, c) -> grid[r][c] = '#') then
                                    yield sq
            ]
            |> List.length

        // Same as findSquaresC but using a HashSet for allTrees
        let findSquaresD (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid
            let isTree struct (r, c) =
                r >= 0 && r < rows
                && c >= 0 && c < cols
                && grid[r][c] = '#'

            let mutable count = 0
            let allTrees = findAllTrees grid |> Array.ofSeq
            for i in 0 .. allTrees.Length - 2 do
                let a = allTrees[i]

                for j in i + 1 .. allTrees.Length - 1 do
                    let b = allTrees[j]

                    let struct (dr, dc) = difference b a
                    if dc > 0 then
                        let v = struct (dc, -dr)
                        let c = add b v
                        let d = add a v
                        if isTree c && isTree d then
                            count <- count + 1

            count

        let findSquaresF (grid: string[]) =
            let struct (rows, cols) = gridDimensions grid
            let inline isTree r c = grid[r][c] = '#'

            let mutable count = 0
            for r in 0 .. rows - 1 do

                for c in 0 .. cols - 1 do

                    if isTree r c then
                        let drMax = min c (rows - r - 2)
                        for dr in 0 .. drMax do

                            let dcMax = min (cols - c - 1) (rows - r - dr - 1)
                            for dc in 1 .. dcMax do

                                if isTree (r + dr) (c + dc)
                                    && isTree (r + dr + dc) (c + dc - dr)
                                    && isTree (r + dc) (c - dr) then
                                    count <- count + 1

            count

        let solve (solver: string[] -> int) (input: string) =
            makeGrid input
            |> solver


// Part 1 Examples
Problem.Part1.examples
|> List.map (Problem.Part1.solve Problem.Part1.findSquaresAlt)
|> List.zip Problem.Part1.answers
|> List.map (fun (result, answer) -> result = answer)
|> List.forall id

// Part 1 Given File
Problem.file
|> Problem.Part1.solve Problem.Part1.findSquaresAlt
// answer: 281

// Part 2 Examples
Problem.Part2.examples
|> List.map (Problem.Part2.solve Problem.Part2.findSquaresF)
|> List.zip Problem.Part2.answers
|> List.map (fun (result, answer) -> result = answer)
|> List.forall id

// Part 2 Given File
Problem.file
|> Problem.Part2.solve Problem.Part2.findSquaresF
// answer: 944
