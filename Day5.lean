import Std.Data.HashSet

def displayLimit := 9999

inductive Button : Type where
| append   : Fin 10 -> Button
| multiply : Fin 10 -> Button
| divide   : Fin 10 -> Button
| replace  : Fin 10 -> Fin 10 -> Button
| octal
| backspace
  deriving Inhabited

def applyButton : Button -> Nat -> Nat
| .append d, n =>
  let target := n * 10 + d
  if target <= displayLimit then target else n
| .multiply d, n =>
  let target := n * d
  if target <= displayLimit then target else n
| .divide d, n => n / d
| .replace a b, n => ((toString n).replace (toString a) (toString b)).toNat!
| .octal, n =>
  let target := (String.ofList (Nat.toDigits 8 n)).toNat!
  if target <= displayLimit then target else n
| .backspace, n => n / 10

def parseDigit (d : Char) : Fin 10 :=
  Fin.mk ((d.toNat - '0'.toNat) % 10) (Nat.mod_lt _ (by decide))

def Button.parse (s : String) : Option Button :=
  match s.toList with
  | '[' :: 'o' :: _ => some .octal
  | '[' :: 'b' :: _ => some .backspace
  | '[' :: '*' :: d :: _ => some <| .multiply <| parseDigit d
  | '[' :: '/' :: d :: _ => some <| .divide   <| parseDigit d
  | '[' :: a :: '-' :: '>' :: b :: _ => some  <| .replace (parseDigit a) (parseDigit b)
  | '[' :: d :: _ => some <| .append <| parseDigit d
  | _ => none

def parse (buttons : List String) : List Button := buttons.map Button.parse |>.reduceOption

partial def sequences (size : Nat) (buttons : List Button) : List (List Button) :=
  match size with
  | 0 => []
  | 1 => buttons.map (fun b => [b])
  | _ => sequences (size - 1) buttons |>.flatMap (fun bs => buttons.map (fun b => b :: bs))

def applyButtons (buttons : List Button) : Nat :=
  buttons.foldl (fun acc cur => applyButton cur acc) 0

partial def traverse (buttons : List Button) (visited : Std.HashSet Nat) (current : Nat) : Std.HashSet Nat :=
  let neighbours := buttons.map (fun b => applyButton b current) |>.filter (fun n => !visited.contains n)
  neighbours.foldl (fun (acc : Std.HashSet Nat) cur => traverse buttons (acc.insert cur) cur) visited

def solve1 (buttons : List Button) : Nat :=
  let allCombinations := [1, 2, 3].flatMap (fun k => sequences k buttons)
  allCombinations.map (fun bs => applyButtons bs) |>.eraseDups.sum

def solve2 (buttons : List Button) : Nat :=
  traverse buttons {} 0 |>.fold (fun acc cur => acc + cur) 0

def main (args : List String) : IO Unit := do
  let fileContent <- IO.FS.readFile "Data/input-5.txt"
  let buttonStrings := fileContent.splitOn " "
  let parsedButtons := parse buttonStrings
  let answer := match args with
  | ["1"] => solve1 parsedButtons
  | ["2"] => solve2 parsedButtons
  | _ => panic! "part number can only be 1 or 2"
  IO.println answer
