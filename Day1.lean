def productOfTop3Ids (l : List Nat) (sortFun : Prod Nat Nat -> Prod Nat Nat -> Bool) : Nat :=
  l
    |>.mergeSort
    |>.splitBy (. == .)
    |>.map (fun x => (x.headD 0, x.length))
    |>.mergeSort sortFun
    |>.map (fun x => x.1)
    |>.take 3
    |>.prod

def parse (lines : Array String) : List Nat :=
  lines
    |>.toList
    |>.map (fun x => x.toNat!)

def main (args : List String) : IO Unit := do
  let lines <- IO.FS.lines "Data/input-1.txt"
  let parsedLines := parse lines
  let answer := match args with
  | ["1"] => productOfTop3Ids parsedLines (fun a b => (a.2 >= b.2))
  | ["2"] => productOfTop3Ids parsedLines (fun a b => (a.2 <= b.2))
  | _ => panic! "part number can only be 1 or 2"
  IO.println answer
