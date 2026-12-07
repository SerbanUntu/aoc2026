partial def fewestInstructionsHelper (str : List Char) (currentSize : Nat) : Nat :=
  let constraints := str
    |>.zipIdx
    |>.foldl (fun acc cur => match cur with
      | ('?', _) => acc
      | (c, idx) => (idx % currentSize, c) :: acc
    ) []

  let constraintsHold : Bool := constraints
    |>.mergeSort (fun a b => a.1 <= b.1)
    |>.splitBy (fun a b => a.1 == b.1)
    |>.map (fun x => x.map (fun y => y.2))
    |>.all (fun x => x.all (fun y => y == x.head!))

  if constraintsHold then currentSize else fewestInstructionsHelper str (currentSize + 1)

def fewestInstructions (str : List Char) : Nat := fewestInstructionsHelper str 1

def main (args : List String) : IO Unit := do
  let fileContent <- IO.FS.readFile "Data/input-4.txt"
  let lines := match args with
  | ["1"] => fileContent.splitOn "\n" |>.map (fun (s : String) => s.trimAscii.copy.toList)
  | ["2"] => [fileContent.toList.filter (fun c => "roygbv?".contains c)]
  | _ => panic! "part number can only be 1 or 2"
  let answer := lines.map (fun x => fewestInstructions x) |>.sum
  IO.println answer
