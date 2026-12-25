open System
open System.Collections.Generic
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

    let example2 = """
svr: aaa bbb
aaa: fft
fft: ccc
bbb: tty
tty: ccc
ccc: ddd eee
ddd: hub
hub: fff
eee: dac
dac: fff
fff: ggg hhh
ggg: out
hhh: out
"""

    let file = File.ReadAllText "2025/input-11.txt"

    [<AutoOpen>]
    module StringExtensions =
        let (==) (a: string) (b: string) =
            a.Equals(b, StringComparison.InvariantCultureIgnoreCase)

    type DeviceId =
        | Named of string
        | You
        | Out
    with
        override this.ToString() =
            match this with
            | Named name -> name
            | You -> "you"
            | Out -> "out"

        static member FromString(s: string) =
            if s == "you" then You
            elif s == "out" then Out
            else Named s

    type Connections = DeviceId list

    type Device = DeviceId * Connections

    [<RequireQualifiedAccess>]
    module Device =
        let init name connections : Device =
            let deviceId = DeviceId.FromString name
            let deviceConns = connections |> Seq.map DeviceId.FromString |> Seq.toList
            deviceId, deviceConns

        let toString (device: Device) =
            let deviceId, connections = device
            let connsStr = connections |> List.map string |> String.concat ", "
            $"{deviceId}: {connsStr}"

    let parse (input: string) =
        input
            .Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries)
            |> Array.map _.Split(' ', StringSplitOptions.RemoveEmptyEntries)
            |> Array.map (fun parts -> (parts[0].TrimEnd(':'), parts[1..]) ||> Device.init)
            |> readOnlyDict

    let countAllPathsOut startingDevice (deviceMap: IReadOnlyDictionary<DeviceId, Connections>)=
        let paths = Dictionary<DeviceId, DeviceId list list>(deviceMap.Count)
        let stack = Stack<DeviceId * DeviceId list>(10_007)

        let rec dfs () =

            match stack.TryPop() with
            | false, _ -> paths
            | true, (Out, path) ->
                let path' = (Out :: path) |> List.rev
                let head = List.head path'
                let existing =
                    match paths.TryGetValue head with
                    | true, v -> v
                    | false, _ -> []
                paths[head] <- path' :: existing
                dfs ()

            | true, (did, path) ->
                let visited = path |> Set.ofList
                if visited |> Set.contains did then
                    printfn $"Cycle detected at device {did} along path %A{path |> List.rev}"
                    dfs ()
                else
                    let path' = did :: path
                    deviceMap[did] |> Seq.iter (fun conn -> stack.Push(conn, path'))
                    dfs ()

        stack.Push(startingDevice, [])
        dfs ()

    let solve1 (input: string) =
        input
        |> parse
        |> countAllPathsOut You


    // Part 2: Count number of paths from 'svr' to 'out' that pass through 'dac' and 'fft' in any order

    let countSpecificPathsOut (deviceMap: IReadOnlyDictionary<DeviceId, Connections>)
                              (scope: Set<DeviceId>) =
        let allPaths = countAllPathsOut (Named "svr") deviceMap
        let requiredDevices = [ DeviceId.Named "dac"; DeviceId.Named "fft" ] |> Set.ofList

        allPaths
        |> Seq.map (fun kvp ->
            let deviceId = kvp.Key
            let paths = kvp.Value
            let filteredPaths =
                paths
                |> List.filter (Set.ofList >> Set.isSubset requiredDevices)
            deviceId, filteredPaths)
        |> readOnlyDict

    let findValidDevices (deviceMap: IReadOnlyDictionary<DeviceId, Connections>) =
        let queue = Queue<DeviceId>(10_007)

        let deviceSet = deviceMap |> Seq.map (fun kvp -> kvp.Key, kvp.Value |> Set.ofList) |> Seq.toList
        let rec backwardSearch (q: Queue<DeviceId>) scope =
            match q.TryDequeue() with
            | false, _ -> scope
            | true, Named "srv" -> scope
            | true, findValue ->
                let inscope = deviceSet |> List.filter (snd >> Set.contains findValue)
                inscope
                |> List.filter (fun (did, _) -> not (scope |> Set.contains did))
                |> List.iter (fst >> q.Enqueue)
                let scope' =
                    inscope
                    |> List.fold (fun acc (did, _) -> acc |> Set.add did) scope
                backwardSearch q scope'

        queue.Enqueue(Named "dac")
        queue.Enqueue(Named "fft")
        let backScope = backwardSearch queue Set.empty

        let rec forwardSearch (q: Queue<DeviceId>) scope =
            match q.TryDequeue() with
            | false, _ -> scope
            | true, Named "srv" -> scope
            | true, Out -> scope
            | true, findKey ->
                let inscope = deviceMap[findKey]
                inscope
                |> List.filter (fun conn -> not (scope |> Set.contains conn))
                |> List.iter q.Enqueue
                let scope' =
                    inscope
                    |> List.fold (fun acc conn -> acc |> Set.add conn) scope
                forwardSearch q scope'

        queue.Enqueue(Named "dac")
        queue.Enqueue(Named "fft")
        forwardSearch queue Set.empty
        |> Set.union backScope


    let solve2 (input: string) =
        input
        |> parse
        |> findValidDevices


// Problem.example
Problem.file
|> Problem.solve1
|> Seq.iter (fun kvp ->
    let deviceId = kvp.Key
    let paths = kvp.Value
    printfn $"Device {deviceId} has {paths.Length} paths to out:"
    paths |> List.iter (fun path -> printfn $"  %A{path}"))

// Problem.example2
Problem.file
|> Problem.solve2
|> Set.toList
|> List.map (function
    | Problem.DeviceId.Named name -> name
    | Problem.DeviceId.You -> "you"
    | Problem.DeviceId.Out -> "out")
|> String.concat ", "

