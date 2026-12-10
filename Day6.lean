import Std.Data.HashMap
import Std.Data.HashSet

@[reducible]
def Graph : Type := Std.HashMap Nat (Std.HashSet Nat)

@[reducible]
def RawCoords : Type := Prod Nat Nat

@[reducible]
def Coords    : Type := Prod Nat Nat

def Coords.print (coords : Coords) : String :=
  (toString coords.1) ++ "," ++ (toString coords.2)

structure Transform where
  rotations : Nat
  flip      : Bool
  deriving Repr, BEq, Hashable, Inhabited

def fixedCoords : Std.HashMap Nat Coords := Std.HashMap.ofList [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]
def referenceKey := 1

def parse (lines : List String) (g : Graph) : Graph :=
  match lines with
  | [] => g
  | l :: ls =>
    match l.splitOn "-" with
    | [keyStr, neighbourStr] =>
      let key := keyStr.toNat!
      let neighbours := neighbourStr |>.splitOn "," |>.map (fun n => n.toNat!)
      let g' := neighbours.foldl (fun acc cur => acc.alter cur (fun os => match os with
        | .some s => s.insert key
        | .none => Std.HashSet.ofList [key]
      )) g
      parse ls (g'.alter key (fun os => match os with
        | .some s => s.insertMany neighbours
        | .none => Std.HashSet.ofList neighbours
      ))
    | _ => unreachable!

partial def updateRank (g : Graph) (currentRanks : Std.HashMap Nat Nat) : Std.HashMap Nat Nat :=
  if g.size == currentRanks.size then currentRanks else updateRank g <|
    g.fold (fun acc key val =>
      match currentRanks.contains key with
      | .true => acc
      | .false =>
        let neighbourRanks := val.toList.map (fun r => currentRanks.get? r) |>.reduceOption
        match neighbourRanks.min? with
        | .none => acc
        | .some m => acc.insert key (m + 1)
    ) currentRanks

def finalRanks (g : Graph) : Std.HashMap Nat Nat :=
  let initialRanks : Std.HashMap Nat Nat := g.fold (fun acc key val =>
    match val.size with
    | 2 | 3 => acc.insert key 0
    | _ => acc
  ) {}
  updateRank g initialRanks

def getHighestRankedNumber (g : Graph) : Nat :=
  let ranks := finalRanks g |>.toList
  ranks
    |>.foldl (fun (acc : Prod Nat Nat) (cur : Prod Nat Nat) => if cur.2 > acc.2 then cur else acc) ranks.head!
    |>.1

partial def moveInDirection (g : Graph) (ranks : Std.HashMap Nat Nat) (currentId : Nat) (pos : RawCoords) (direction : Prod Nat Nat) (coordMap : Std.HashMap Nat RawCoords) (isFirst : Bool) : Prod (Std.HashMap Nat RawCoords) (Prod Nat RawCoords) :=
  let neighbours := g.get! currentId
  let m1 := coordMap.insert currentId pos
  if !isFirst && (neighbours.filter (fun n => ranks.get! n > ranks.get! currentId) |>.isEmpty) then (m1, currentId, pos) else
    if neighbours.filter (fun n => (ranks.get! n == ranks.get! currentId) && !coordMap.contains n) |>.isEmpty then (m1, currentId, pos) else
      let next := neighbours.filter (fun n => (ranks.get! n == ranks.get! currentId) && !coordMap.contains n) |>.toList |>.head!
      let nextPos : RawCoords := (pos.1 + direction.1, pos.2 + direction.2)
      moveInDirection g ranks next nextPos direction m1 .false

partial def mapRanks (g : Graph) (ranks : Std.HashMap Nat Nat) (currentRank : Nat) (corner : Nat) (coordMap : Std.HashMap Nat RawCoords) : Std.HashMap Nat RawCoords :=
 let m1 := coordMap.insert corner (currentRank, currentRank)
 if (g.get! corner |>.toList.filter (fun n => ranks.get! n == ranks.get! corner) |>.isEmpty) then m1 else
  let sameRank := g.get! corner |>.filter (fun n => ranks.get! n == ranks.get! corner) |>.toList
  let (right, down) := match currentRank with
  | 0 => (sameRank.head!, sameRank.tail!.head!)
  | _ =>
    let sr1 := sameRank.head!
    let sr2 := sameRank.tail!.head!
    let sr1lowerCoords := m1.get! <| g.get! sr1 |>.filter (fun n => ranks.get! n < ranks.get! sr1) |>.toList.head!
    let sr2lowerCoords := m1.get! <| g.get! sr2 |>.filter (fun n => ranks.get! n < ranks.get! sr2) |>.toList.head!
    if sr1lowerCoords.1 < sr2lowerCoords.1 then (sr2, sr1) else (sr1, sr2)

  let downSet := g.get! down
  let newCorner := g.get! right |>.filter (fun n => downSet.contains n && n != corner) |>.toList.head!

  let (m2, topRight, posTr)   := moveInDirection g ranks right (currentRank + 1, currentRank) (1, 0) m1 .true
  let (m3, bottomLeft, posBl) := moveInDirection g ranks down  (currentRank, currentRank + 1) (0, 1) m2 .true
  let (m4, _, _)              := moveInDirection g ranks topRight posTr (0, 1) m3 .true
  let (m5, _, _)              := moveInDirection g ranks bottomLeft posBl (1, 0) m4 .true
  mapRanks g ranks (currentRank + 1) newCorner m5

def mapRawCoords (g : Graph) : Std.HashMap Nat RawCoords :=
  let ranks := finalRanks g
  let start := g.filter (fun _ val => val.size == 2) |>.toList.head!.1
  mapRanks g ranks 0 start {}

partial def applyTransforms (initial : RawCoords) (side : Nat) (transform : Transform) : Coords :=
  match (transform.rotations, transform.flip) with
  | (0, .false) => initial
  | (0, .true) => (side - initial.1 - 1, initial.2)
  | (x, _) => applyTransforms (side - initial.2 - 1, initial.1) side <| Transform.mk (x - 1) transform.flip

def applyOffset (initial : RawCoords) (offset : Prod Nat Nat) : Coords :=
  (initial.1 + offset.1, initial.2 + offset.2)

def mapRealCoords (g : Graph) : Std.HashMap Nat Coords :=
  let squareSide := g.size.toFloat.sqrt.toUInt64.toNat
  let referenceCoords := fixedCoords.get! referenceKey
  let rawCoords := mapRawCoords g

  let configurations : List (Prod Nat Bool) := [(0, .false), (1, .false), (2, .false), (3, .false), (0, .true), (1, .true), (2, .true), (3, .true)]
  let transforms := configurations.map (fun c => Transform.mk c.1 c.2)
  let correctTransform := transforms.filter (fun t =>
    let rawReferenceCoords := applyTransforms (rawCoords.get! referenceKey) squareSide t
    let offset := (referenceCoords.1 - rawReferenceCoords.1, referenceCoords.2 - rawReferenceCoords.2)
    fixedCoords.all (fun key val => applyOffset (applyTransforms (rawCoords.get! key) squareSide t) offset == val)
  ) |>.head!

  let rawReferenceCoords := applyTransforms (rawCoords.get! referenceKey) squareSide correctTransform
  let correctOffset := (referenceCoords.1 - rawReferenceCoords.1, referenceCoords.2 - rawReferenceCoords.2)

  rawCoords.map (fun _ val => applyOffset (applyTransforms val squareSide correctTransform) correctOffset)

def main (args : List String) : IO Unit := do
  let lines <- IO.FS.lines "Data/input-6.txt"
  let graph := parse lines.toList {}
  let answer := match args with
  | ["1"] => toString <| getHighestRankedNumber graph
  | ["2"] => mapRealCoords graph |>.get! 2026 |>.print
  | _ => panic! "part number can only be 1 or 2"
  IO.println answer
