#r "nuget: Flips"

open System
open System.Collections.Generic
open System.IO

module Problem =

    let given = """
[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}
"""

    let file = File.ReadAllText "2025/input-10.txt"

    type Indicator = char
    module Indicator =
        let toggle = function
            | '#' -> '.'
            | '.' -> '#'
            | ch -> failwithf $"Invalid indicator char: %c{ch}"

    type Indicators = Indicator[]
    module Indicators =
        let init length: Indicators =
            Array.create length '.'

        let toggle (indexes: int[]) (indicators: Indicators) : Indicators =
            let indicators' = Array.copy indicators
            for i in indexes do
                indicators'[i] <- Indicator.toggle indicators[i]
            indicators'

    type Button =
        {
            wiredTo: int[]
        }
    type Buttons = Button list

    type Joltage = int16

    type Joltages = Joltage[]
    module Joltages =
        let init (length: int) : Joltages =
            Array.create length 0s

        let adjust (indexes: int[]) (joltages: Joltages) : Joltages =
            let joltages' = Array.copy joltages
            for i in indexes do
                joltages'[i] <- joltages'[i] + 1s
            joltages'

        let toString (joltages: Joltages) : string =
            String.Join(",", joltages)

    type Machine =
        {
            indicatorsGoal: Indicators
            buttons: Buttons
            requiredJoltages: Joltages
        }

    let parseIndicators (input: string) : Indicators =
        input.ToCharArray()

    let parseButtonSchematics (input: string) =
        let parts =
            input
                .Trim([|'('; ')'|])
                .Split([|','|], StringSplitOptions.RemoveEmptyEntries)
        { wiredTo = parts |> Array.map int }

    let parseJoltages (input: string) =
        input.Trim([|'{' ; '}'|])
            .Split([|','|], StringSplitOptions.RemoveEmptyEntries)
        |> Array.map Int16.Parse

    let parseMachinePieces (lineParts: string[]) : Machine =
        let indicators = lineParts[0].Trim([|'['; ']'|]) |> parseIndicators

        let buttons =
            lineParts[1 .. (lineParts.Length - 2)]
            |> Array.map parseButtonSchematics
            |> Array.toList

        let joltages = Array.last lineParts |> parseJoltages

        {
            indicatorsGoal = indicators
            buttons = buttons
            requiredJoltages = joltages
        }

    // implement a breadth-first search to find the minimum button presses to reach the goal indicators
    let bfsMinPresses machine =
        let numIndicators = machine.indicatorsGoal.Length
        let initialState = Indicators.init numIndicators
        let goalKey = String machine.indicatorsGoal

        if initialState = machine.indicatorsGoal then Some 0
        else
            let queue = Queue<Indicators * int>()
            let visited = HashSet<string>()

            queue.Enqueue((initialState, 0))
            visited.Add(String initialState) |> ignore

            let rec bfs () =
                if queue.Count = 0 then
                    None
                else
                    let currentState, presses = queue.Dequeue()

                    let rec loop presses' buttons =
                        match buttons with
                        | [] -> presses'
                        | button::buttons' ->
                            let newState = currentState |> Indicators.toggle button.wiredTo
                            let stateKey = String newState

                            if stateKey = goalKey then
                                Some (presses + 1)
                            elif visited.Contains(stateKey) then
                                loop presses' buttons'
                            else
                                visited.Add(stateKey) |> ignore
                                queue.Enqueue((newState, presses + 1))
                                loop presses' buttons'

                    match loop None machine.buttons with
                    | None -> bfs ()
                    | result -> result

            bfs ()

    let parse (input: string) =
        input
            .Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries)
            |> Array.map _.Split(' ', StringSplitOptions.RemoveEmptyEntries)
            |> Array.map parseMachinePieces

    let solve1 (input: string) =
        input
        |> parse
        |> Array.map bfsMinPresses
        |> Array.sumBy (Option.defaultValue 0)

    // Part 2
    // Implement algorithm to find the minimum button presses to reach the required joltages;

    // The greedy approach fails in some important ways
    // 1. it tests current state >= required state and that overshoots the answer is NOT allowed
    // 2. it has no mechanism to backtrack if it overshoots or heads down a wrong path
    let greedyMinPresses (logger: Printf.TextWriterFormat<_> -> unit) machine =
        let required = machine.requiredJoltages
        let current = Joltages.init required.Length
        let buttonPresses = Array.create machine.buttons.Length 0

        let rec solve presses =
            logger $"Current joltages: %A{current}, Required: %A{required}, Button presses: %A{buttonPresses}"
            if Array.forall2 (>=) current required then
                logger $"\t\tReached required joltages with %d{presses} presses."
                Some presses
            else
                // Find joltages still needing charge
                let deficits =
                    current
                    |> Array.zip required
                    |> Array.mapi (fun i (req, cur) -> i, max 0s (req - cur))
                    |> Array.filter (snd >> (<>) 0s)

                logger $"\tDeficits: %A{deficits}"
                if deficits.Length = 0 then Some presses
                else
                    // Score each button by efficiency
                    let scoreButton (button: Button) =
                        let hits =
                            button.wiredTo
                            |> Array.filter (fun idx ->
                                             deficits
                                             |> Array.tryFind (fst >> (=) idx)
                                             |> Option.isSome
                                             )
                        if hits.Length = 0 then -1.0
                        else float hits.Length // Could weight by deficit size

                    let bestButtonIdx =
                        machine.buttons
                        |> List.mapi (fun i b -> i, scoreButton b)
                        |> List.maxBy snd
                        |> fst
                    logger $"\tBest button to press: %d{bestButtonIdx} -> %A{machine.buttons[bestButtonIdx].wiredTo}"

                    let bestButton = machine.buttons[bestButtonIdx]
                    for idx in bestButton.wiredTo do
                        current[idx] <- current[idx] + 1s
                    buttonPresses[bestButtonIdx] <- buttonPresses[bestButtonIdx] + 1
                    logger $"\tPressed button %d{bestButtonIdx}, pressed %d{buttonPresses[bestButtonIdx]} times, new joltages: %A{current}"

                    solve (presses + 1)

        solve 0

    // Solve using constraint satisfaction problem (CSP) approach with backtracking
    let cspMinPresses (logger: Printf.TextWriterFormat<_> -> unit) machine =
        let required = machine.requiredJoltages
        let buttons = machine.buttons
        let numButtons = buttons.Length
        let numJoltages = required.Length

        // Build constraint matrix: which buttons affect which joltages
        let buttonImpact = Array2D.zeroCreate numButtons numJoltages
        for btnIdx = 0 to numButtons - 1 do
            for joltIdx in buttons[btnIdx].wiredTo do
                buttonImpact[btnIdx, joltIdx] <- 1s

        // Compute bounds for each button
        let maxPresses =
            let mapping btn =
                if btn.wiredTo |> Array.isEmpty then 0
                else
                    btn.wiredTo
                    |> Array.map (fun j -> int required[j])
                    |> Array.max

            buttons |> List.map mapping

        let mutable bestSolution = None

        let rec search (buttonPresses: int[]) (currentJoltages: Joltages) depth =
            logger $"CSP depth %d{depth}: presses=%A{buttonPresses}, joltages=%s{Joltages.toString currentJoltages}"

            // Check if solution
            if Array.forall2 (=) currentJoltages required then
                let total = Array.sum buttonPresses
                logger $"\tFound solution: %d{total} presses"
                match bestSolution with
                | None -> bestSolution <- Some total
                | Some best when total < best -> bestSolution <- Some total
                | _ -> ()
                true
            // Pruning: overshot or exceeded best known solution
            elif Array.exists2 (>) currentJoltages required then
                logger $"\tPruned: overshot"
                false
            elif bestSolution.IsSome && Array.sum buttonPresses >= bestSolution.Value then
                logger $"\tPruned: exceeds best"
                false
            elif depth >= numButtons then
                logger $"\tPruned: max depth"
                false
            else
                // Try pressing button[depth] different amounts
                let mutable found = false
                for presses = 0 to maxPresses[depth] do
                    buttonPresses[depth] <- presses
                    let newJoltages = Array.copy currentJoltages
                    for _ = 1 to presses do
                        for idx in buttons[depth].wiredTo do
                            newJoltages[idx] <- newJoltages[idx] + 1s

                    if search buttonPresses newJoltages (depth + 1) then
                        found <- true

                buttonPresses[depth] <- 0
                found

        let initialPresses = Array.zeroCreate numButtons
        let initialJoltages = Joltages.init numJoltages

        search initialPresses initialJoltages 0 |> ignore
        bestSolution

    open Flips
    open Flips.Types

    // Solve using Integer Linear Programming (ILP)
    // Decision variables: number of presses per button
    // Objective: minimize total presses
    // Constraints: resulting joltages must equal required joltages
    let ilpMinPresses (logger: Printf.TextWriterFormat<_> -> unit) machine =
        let required = machine.requiredJoltages
        let buttons = machine.buttons |> List.toArray
        let numButtons = buttons.Length
        let numJoltages = required.Length

        logger $"ILP: %d{numButtons} buttons, %d{numJoltages} joltages, required: %A{required}"

        // Decision variables: how many times to press each button
        let buttonVars =
            let maxRequired = required |> Array.max |> float
            [|
               for i in 0 .. numButtons - 1 ->
                   i, Decision.createInteger $"button_%d{i}" 0.0 maxRequired
            |]
            |> Map.ofArray

        // Objective: minimize total button presses
        let objective =
            Objective.create "MinimizePresses" Minimize
                (buttonVars
                 |> Map.values
                 |> Seq.sumBy (fun v -> 1.0 * v)
                )
                // (List.sum [ for KeyValue(_, v) in buttonVars -> 1.0 * v ])

        // Constraints: each joltage must equal its required value
        let constraints = ConstraintBuilder "joltage" {
            for joltIdx in 0 .. numJoltages - 1 ->
                (float required[joltIdx]) ==
                (buttons
                 |> Array.indexed
                 |> Array.filter (fun (_, btn) -> Array.contains joltIdx btn.wiredTo)
                 |> Array.map (fun (btnIdx, _) -> 1.0 * buttonVars[btnIdx])
                 |> Array.sum
                )
        }

        // Constraints: alternative, manual way to build constraints
        // let constraints =
        //     [
        //         for joltIdx in 0 .. numJoltages - 1 do
        //             let affectedButtons =
        //                 [
        //                     for btnIdx in 0 .. numButtons - 1 do
        //                         if Array.contains joltIdx buttons[btnIdx].wiredTo then
        //                             yield 1.0 * buttonVars[btnIdx]
        //                 ]
        //
        //             if affectedButtons.IsEmpty then
        //                 if required[joltIdx] <> 0s then
        //                     logger $"Warning: Joltage %d{joltIdx} requires %d{required[joltIdx]} but no buttons affect it"
        //                 let leZero = LinearExpression.OfFloat 0.0
        //                 let leReqd = LinearExpression.OfFloat (float required[joltIdx])
        //                 yield Constraint.create $"joltage_%d{joltIdx}" (leZero == leReqd)
        //             else
        //                 yield Constraint.create $"joltage_%d{joltIdx}"
        //                     (List.sum affectedButtons == float required[joltIdx])
        //     ]

        // Build and solve model
        let model =
            Model.create objective
            |> Model.addConstraints constraints

        let settings = { Settings.basic with MaxDuration = 60_000L }

        match Solver.solve settings model with
        | Optimal solution ->
            let values = Solution.getValues solution buttonVars
            let totalPresses =
                values
                |> Map.toSeq
                |> Seq.sumBy (snd >> int)
            logger $"ILP found optimal solution: %d{totalPresses} presses"
            Some totalPresses
        | Infeasible reason ->
            logger $"ILP infeasible: %s{reason}"
            None
        | Unbounded reason ->
            logger $"ILP unbounded: %s{reason}"
            None
        | Unknown reason ->
            logger $"ILP unknown: %s{reason}"
            None


    let solve2 logger (input: string) =
        input
        |> parse
        // |> Array.map (greedyMinPresses logger)
        // |> Array.map (cspMinPresses logger)
        |> Array.map (ilpMinPresses logger)
        |> Array.sumBy (Option.defaultValue 0)

let ignoredLogger (_: Printf.TextWriterFormat<'a>) = ()


#time
Problem.file
|> Problem.solve1
|> printfn "Part 1: %A"

Problem.given
|> Problem.solve2 ignoredLogger
|> printfn "Part 2 (given example): %A"

Problem.file
|> Problem.solve2 ignoredLogger
|> printfn "Part 2: %A"
// 21111 is answer

let std = Console.Out
try
    use writer = new StreamWriter("2025/output.txt", false)
    writer.AutoFlush <- true
    Console.SetOut(writer)

    Problem.file
    |> Problem.solve2 printfn
    |> eprintfn "Part 2: %A"

finally
    Console.SetOut(std)
