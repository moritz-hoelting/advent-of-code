import Day05.Util

def reachable (buttons : Array Button) : Array Nat :=
  Id.run do
    let mut visited : Array Nat := #[0]
    let mut frontier : Array Nat := #[0]
    while !frontier.isEmpty do
      let mut next : Array Nat := #[]
      for n in frontier do
        for button in buttons do
          let result := pressButton n button
          let result := if result > 9999 then n else result
          if !visited.contains result then
            visited := visited.push result
            next := next.push result
      frontier := next
    return visited

def part2 (line : String) : Nat :=
  let buttons := parseButtons line
  (reachable buttons).sum
