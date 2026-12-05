inductive Button where
  | append (value : Nat)
  | multiply (value : Nat)
  | divide (value : Nat)
  | replace (a b : Nat)
  | octal
  | backspace
  deriving Repr, DecidableEq

def parseButton (s : String) : Option Button := do
  if s == "[oct]" then
    pure .octal
  else if s == "[bksp]" then
    pure .backspace
  else if s.startsWith "[*" then
    let n := s.drop 2 |>.toString.dropEnd 1 |>.toString
    let n ← n.toNat?
    pure (.multiply n)
  else if s.startsWith "[/" then
    let n := s.drop 2 |>.toString.dropEnd 1 |>.toString
    let n ← n.toNat?
    pure (.divide n)
  else if s.startsWith "[" && s.contains '>' then
    let parts := s.drop 1 |>.toString.dropEnd 1 |>.toString.splitOn "->"
    match parts with
    | [a, b] =>
      let a ← a.toNat?
      let b ← b.toNat?
      pure (.replace a b)
    | _ => none
  else if s.startsWith "[" then
    let n := s.drop 1 |>.toString.dropEnd 1 |>.toString
    let n ← n.toNat?
    pure (.append n)
  else
    none

def parseButtons (line : String) : Array Button :=
  (line.splitOn " ").filterMap parseButton |>.toArray

def toOctal (n : Nat) : Nat :=
  (List.range (Nat.log2 n / 3 + 1)).foldl
    (fun acc i => acc + ((n / 8^i) % 8) * 10^i) 0

def pressButton (n : Nat) : Button → Nat
  | .append a =>
      if n == 0 then a
      else (n * 10 ^ (toString a).length) + a
  | .multiply a =>
      n * a
  | .divide a =>
      if a == 0 then n else n / a
  | .replace src dst =>
      let s := (toString n).map fun c =>
        if c.toNat - 48 == src then
          Char.ofNat (dst + 48)
        else c
      s.toNat?.getD 0
  | .octal => toOctal n
  | .backspace =>
      n / 10

def pressButtons (buttons : Array Button) : Nat :=
  buttons.foldl pressButton 0

def combinationsUpTo (arr : Array Button) (maxLen : Nat) : Array (Array Button) := Id.run do
  let mut result := #[#[]]
  let mut current := #[#[]]

  for _ in [:maxLen] do
    let mut next := #[]
    for seq in current do
      for el in arr do
        next := next.push (seq.push el)
    result := result ++ next
    current := next

  return result