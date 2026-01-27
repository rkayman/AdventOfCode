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
            let (deviceId, connections) = device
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
    
    let countSpecificPathsOut (deviceMap: IReadOnlyDictionary<DeviceId, Connections>) =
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
        
        queue.Enqueue(Named "dac")
        queue.Enqueue(Named "fft")
        let deviceSet = deviceMap |> Seq.map (fun kvp -> kvp.Key, kvp.Value |> Set.ofList) |> Seq.toList
        let backwardSearch (q: Queue<DeviceId>) scope =
            while q.Count > 0 do
                let findValue = q.Dequeue()
                let inscope = deviceSet |> List.filter (snd >> Set.contains findValue)
                
                
            
        while queue.Count > 0 do
            let current = queue.Dequeue()
            let 
            if not (scope |> Set.contains current) then
                scope <- scope |> Set.add current
                let parents =
                    deviceMap
                    |> Seq.filter (fun kvp -> kvp.Value |> List.contains current)
                    |> Seq.map (fun kvp -> kvp.Key)
                parents |> Seq.iter queue.Enqueue
        
        deviceMap
        |> Seq.filter (fun kvp ->
            let deviceId = kvp.Key
            let connections = kvp.Value
            connections |> List.contains (Named "dac") || connections |> List.contains (Named "fft"))
        |> Seq.map (fun kvp -> kvp.Key)
        |> Seq.toList
    
    let solve2 (input: string) =
        input
        |> parse
        |> countSpecificPathsOut 


// Problem.example
Problem.file
|> Problem.solve1
|> Seq.iter (fun kvp ->
    let deviceId = kvp.Key
    let paths = kvp.Value
    printfn $"Device {deviceId} has {paths.Length} paths to out:"
    paths |> List.iter (fun path -> printfn $"  %A{path}"))

Problem.example2
// Problem.file
|> Problem.solve2

let required = 
    [ Problem.DeviceId.Named "dac"
      Problem.DeviceId.Named "fft" ]
    |> Set.ofList
Problem.file
|> Problem.parse
|> Seq.filter (fun kvp ->
    let conns = kvp.Value |> Set.ofList
    conns |> Set.intersect required |> Set.count > 0)
