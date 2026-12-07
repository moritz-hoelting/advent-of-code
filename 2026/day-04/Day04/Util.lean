inductive Color : Type
  | red
  | orange
  | yellow
  | green
  | blue
  | violet
  | none
  deriving Repr, DecidableEq, BEq, Inhabited

def parseColor (c : Char) : Color :=
  match c with
  | 'r' => Color.red
  | 'o' => Color.orange
  | 'y' => Color.yellow
  | 'g' => Color.green
  | 'b' => Color.blue
  | 'v' => Color.violet
  | '?' => Color.none
  | _ => Color.none

def parseLine (line : String) : Array Color :=
  (line.toList.map parseColor).toArray

def elementsAtStep (arr : Array Color) (k d : Nat) : List Color :=
  (List.range arr.size).filterMap fun i => if i * k + d < arr.size then arr[i * k + d]? else none

def hasSingleColor (colors : List Color) : Bool :=
  (colors.filter (fun a => a != Color.none)).eraseDups.length <= 1

def solveCode (code : Array Color) : Nat :=
  let n := code.size
  (List.range n).find?
      (fun k =>
        k > 0 && (List.range k).all (fun d => hasSingleColor (elementsAtStep code k d))) |>.getD
    n