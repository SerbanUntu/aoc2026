def pattern := "roygbv".toList

def distance (current : Char) (next : Char) : Nat :=
  let indexDiff := (6 + pattern.findIdx (. == next) - pattern.findIdx (. == current)) % 6
  match compare indexDiff 0 with
  | .eq => 6
  | _   => indexDiff

def waypointValue : Char -> Nat
| 'r'      => 6
| waypoint => pattern.findIdx (. == waypoint)

def computeDistance (currentState : Char) (waypoints : List Char) (sortFun : Char -> Char -> Bool) : Nat :=
  waypoints
    |>.mergeSort sortFun
    |>.foldl (fun (count, current) next => (count + (distance current next), next)) (0, currentState)
    |>.1

def main (args : List String) : IO Unit := do
  let fileContent <- IO.FS.readFile "Data/input-2.txt"
  let waypoints := fileContent.toList
  let answer := match args with
  | ["1"] => computeDistance 'r' waypoints (fun _ _ => true)
  | ["2"] => computeDistance 'r' waypoints (fun a b => waypointValue a >= waypointValue b)
  | _ => panic! "part number can only be 1 or 2"
  IO.println answer
