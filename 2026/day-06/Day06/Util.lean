import Std

abbrev Graph :=
  Std.HashMap Nat (Std.HashSet Nat)

abbrev Coordinate :=
  Int × Int

abbrev Grid :=
  Std.HashMap Coordinate Nat

def parseLine (line : String) : Nat × Std.HashSet Nat :=
  Id.run do
    let parts := line.splitOn "-"
    let key := parts[0]!.toNat!
    let values := parts[1]!.splitOn ","
    let mut valueSet : Std.HashSet Nat := {}
    for value in values do
      valueSet := valueSet.insert value.toNat!
    (key, valueSet)

def toAdjacency (connections : List (Nat × Std.HashSet Nat)) : Graph :=
  connections.foldl
    (fun (graph : Graph) (key, values) =>
      values.toList.foldl
        (fun (graph : Graph) neighbor =>
          let keyNeighbors := (graph[key]?).getD {}
          let neighborNeighbors := (graph[neighbor]?).getD {}
          let graph := graph.insert key (keyNeighbors.insert neighbor)
          graph.insert neighbor (neighborNeighbors.insert key))
        graph)
    ({} : Graph)

def walkBorder (graph : Graph) (previous current : Nat) : List Nat :=
  Id.run do
    let mut result := [current]
    let mut prev := previous
    let mut curr := current
    while true do
      let neighbors := ((graph[curr]?).getD {}).toList
      let next := neighbors.find? (fun n => n != prev && ((graph[n]?).getD {}).size <= 3)
      match next with
      | none =>
        break
      | some n =>
        if ((graph[n]?).getD {}).size == 2 then
          result := result ++ [n]
          break
        result := result ++ [n]
        prev := curr
        curr := n
    return result

def commonNeighbors (graph : Graph) (a b : Nat) : List Nat :=
  let na := (graph[a]?).getD {}
  let nb := (graph[b]?).getD {}
  na.toList.filter (fun n => nb.contains n)

def reconstructGrid (graph : Graph) : Grid × (Nat × Nat) :=
  Id.run do
    let corners :=
      graph.toList.filterMap fun (key, values) => if values.size == 2 then some key else none
    let start := corners.head!
    let neighbors := (graph[start]?).getD {}
    let first :: second :: _ := neighbors.toList
      | panic! "Expected two corner neighbors"
    let topBorder := walkBorder graph start first
    let leftBorder := walkBorder graph start second
    let mut grid : Grid := ({} : Grid).insert (0, 0) start
    for (id, offset) in topBorder.zipIdx do
      grid := grid.insert (offset + 1, 0) id
    for (id, offset) in leftBorder.zipIdx do
      grid := grid.insert (0, offset + 1) id
    for y in [1:leftBorder.length + 1] do
      for x in [1:topBorder.length + 1] do
        let above := (grid.get? (x, y - 1)).get!
        let left := (grid.get? (x - 1, y)).get!
        let candidates := commonNeighbors graph above left
        let candidate :=
          candidates.find? fun n =>
            !grid.contains (x, y) && !grid.toList.any (fun (_, value) => value == n)
        match candidate with
        | some node =>
          grid := grid.insert (x, y) node
        | none =>
          panic! s!"Could not find node at ({x}, {y})"
    return (grid, (topBorder.length + 1, leftBorder.length + 1))
