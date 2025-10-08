//  Game of Life in F#

open System

/// A cell position 
type Pos = int * int

/// Default starting configuration
let initialLiveCells : Set<Pos> =
    [ (0, 1); (1, 2); (2, 0); (2, 1); (2, 2) ] |> Set.ofList
/// Number of iterations 
let iterations = 1
let neighborOffsets : Pos list =
    [ for dr in -1 .. 1 do
        for dc in -1 .. 1 do
            if not (dr = 0 && dc = 0) then yield (dr, dc) ]

/// Given a position, it will return the 8 neighboring positions
let neighbors (r, c) =
    neighborOffsets |> Seq.map (fun (dr, dc) -> (r + dr, c + dc))
let neighborCounts (live: Set<Pos>) : Map<Pos, int> =
    live
    |> Seq.collect neighbors
    |> Seq.fold (fun (m: Map<Pos, int>) pos ->
        let current = defaultArg (m.TryFind pos) 0
        m.Add(pos, current + 1)) Map.empty

///  using Conway's rules.
let step (live: Set<Pos>) : Set<Pos> =
    let counts = neighborCounts live
    counts
    |> Seq.choose (fun kv ->
        let pos, count = kv.Key, kv.Value
        let aliveNow = live.Contains pos
        if (aliveNow && (count = 2 || count = 3)) || (not aliveNow && count = 3) then
            Some pos
        else
            None)
    |> Set.ofSeq

/// Run n iterations starting from `start`.
let run (start: Set<Pos>) (n: int) : Set<Pos> =
    seq { 1 .. n }
    |> Seq.fold (fun acc _ -> step acc) start

[<EntryPoint>]
let main _argv =
    let final = run initialLiveCells iterations
    let sorted = final |> Seq.sort |> Seq.toList
    printfn "Final living cells after %d iterations:" iterations
    if List.isEmpty sorted then
        printfn "  (none)"
    else
        sorted |> List.iter (fun (r, c) -> printfn "  (%d, %d)" r c)

    printfn "Total living cells: %d" (Set.count final)
    0
