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

    let countAllPathsOut (deviceMap: IReadOnlyDictionary<DeviceId, Connections>)=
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

        stack.Push(You, []) 
        dfs ()

    let solve1 (input: string) =
        input
        |> parse
        |> countAllPathsOut


// Problem.example
Problem.file
|> Problem.solve1
|> Seq.iter (fun kvp ->
    let deviceId = kvp.Key
    let paths = kvp.Value
    printfn $"Device {deviceId} has {paths.Length} paths to out:"
    paths |> List.iter (fun path -> printfn $"  %A{path}"))

