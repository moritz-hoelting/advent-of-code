import Day07

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let (x, y) := part1 lines.toList
  IO.println s!"Part 1: {x},{y}"