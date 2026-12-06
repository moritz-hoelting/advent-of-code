import Day06.Util

abbrev Positions := Std.HashMap Nat Coordinate

def toPositions (grid : Grid) : Positions :=
  grid.toList.foldl (fun acc (coord, id) =>
    acc.insert id coord
  ) ({} : Std.HashMap Nat Coordinate)

def rotate90 (p : Coordinate) : Coordinate :=
  (-p.2, p.1)

def reflectX (p : Coordinate) : Coordinate :=
  (-p.1, p.2)

def orientations (p : Coordinate) : List Coordinate :=
  let rotations := [
    p,
    rotate90 p,
    rotate90 (rotate90 p),
    rotate90 (rotate90 (rotate90 p))
  ]

  rotations ++ rotations.map reflectX

def findOrientation
    (positions : Positions)
    (pos1 pos2 pos3 : Coordinate) : Coordinate → Coordinate := Id.run do

  let p1 := positions.get! 1
  let p2 := positions.get! 2
  let p3 := positions.get! 3

  let relative2 := (p2.1 - p1.1, p2.2 - p1.2)
  let relative3 := (p3.1 - p1.1, p3.2 - p1.2)

  let target2 := (pos2.1 - pos1.1, pos2.2 - pos1.2)
  let target3 := (pos3.1 - pos1.1, pos3.2 - pos1.2)

  let candidates := [
    (fun p => p),
    (fun p => rotate90 p),
    (fun p => rotate90 (rotate90 p)),
    (fun p => rotate90 (rotate90 (rotate90 p))),
    (fun p => reflectX p),
    (fun p => rotate90 (reflectX p)),
    (fun p => rotate90 (rotate90 (reflectX p))),
    (fun p => rotate90 (rotate90 (rotate90 (reflectX p))))
  ]

  for transform in candidates do
    if transform relative2 == target2 &&
       transform relative3 == target3 then
      return transform

  panic! "No matching orientation found"

def transformCoordinates
    (positions : Positions)
    (target : Nat)
    (pos1 pos2 pos3 : Coordinate) : Coordinate := Id.run do

  let p1 := positions.get! 1
  let p := positions.get! target

  let orientation := findOrientation positions pos1 pos2 pos3

  let relative := (p.1 - p1.1, p.2 - p1.2)
  let transformed := orientation relative

  return (
    transformed.1 + pos1.1,
    transformed.2 + pos1.2
  )

def part2 (lines : List String) (target : Nat) (pos1 pos2 pos3 : Coordinate) : Coordinate :=
  let connections := lines.map parseLine
  let adjacency := toAdjacency connections
  let (grid, _) := reconstructGrid adjacency
  let positions := toPositions grid
  transformCoordinates positions target pos1 pos2 pos3
