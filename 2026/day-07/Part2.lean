import Day07

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let (x, y) <- part2 lines.toList "X"
  IO.println s!"Part 2: {x},{y}"
