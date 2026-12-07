import Std

abbrev Coordinate := Int × Int

inductive Instruction where
  | at       (coord : Coordinate)
  | offset   (dx dy : Int) (refName : String)
  | between  (a b : String)
  deriving Repr, BEq, Inhabited

abbrev Instructions := List (String × Instruction)

def parseInt (s : String) : Option Int :=
  if s.startsWith "+" then
    (String.drop s 1).toString.toInt?
  else
    s.toInt?

def parseCoord (s : String) : Option Coordinate := do
  let parts := s.splitOn ","
  if parts.length != 2 then
    none
  else
    let x <- parseInt parts[0]!
    let y <- parseInt parts[1]!
    some (x, y)

def parseInstruction (line : String) :
    Option (String × Instruction) := do
  let parts := line.splitOn " is "
  if parts.length != 2 then
    none
  else
    let name := parts[0]!
    let description := parts[1]!

    if description.startsWith "at " then
      let coord <- parseCoord
        ((String.drop description 3).toString)
      some (name, Instruction.at coord)

    else if description.startsWith "between " then
      let locations :=
        ((String.drop description 8).toString).splitOn " and "
      if locations.length != 2 then
        none
      else
        some (name, Instruction.between
          locations[0]! locations[1]!)

    else
      let parts := description.splitOn " from "
      if parts.length != 2 then
        none
      else
        let (dx, dy) <- parseCoord parts[0]!
        some (name, Instruction.offset dx dy parts[1]!)
