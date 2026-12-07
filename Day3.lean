def countSquares (grid : Array (Array Char)) (rangeGen : Nat -> Std.Rco Nat) : Nat := Id.run do
  let mut count : Nat := 0
  for size in 2...grid.size + 1 do
    for rowIdx in 0...grid.size - size + 1 do
      for colIdx in 0...grid[rowIdx]!.size - size + 1 do
        for offset in rangeGen size do
          if grid[rowIdx]![colIdx + offset]! == '#'
            && grid[rowIdx]![colIdx + offset]! == grid[rowIdx + offset]![colIdx + size - 1]!
            && grid[rowIdx]![colIdx + offset]! == grid[rowIdx + size - 1 - offset]![colIdx]!
            && grid[rowIdx]![colIdx + offset]! == grid[rowIdx + size - 1]![colIdx + size - 1 - offset]! then
            count := count + 1
  count

def main (args : List String) : IO Unit := do
  let lines <- IO.FS.lines "Data/input-3.txt"
  let grid := lines.map (fun s => s.toList.toArray)
  let answer := match args with
  | ["1"] => countSquares grid (fun _ => 0...1)
  | ["2"] => countSquares grid (fun size => 0...size - 1)
  | _ => panic! "part number can only be 1 or 2"
  IO.println answer
