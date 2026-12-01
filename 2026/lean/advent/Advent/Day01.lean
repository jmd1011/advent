import Std.Data.HashMap

open Std

namespace Day01

abbrev ContainerMap := HashMap Nat Nat

def parse (input : String) : List Nat :=
  input.splitOn "\n" |>.filterMap (·.trimAscii.toNat?)

def buildMap (nums : List Nat) : HashMap Nat Nat :=
  nums.foldl (fun res num => res.insert num (res.getD num 0 + 1)) {}

def solve (f : Nat × Nat -> Nat × Nat -> Bool) (nums : ContainerMap) : Nat :=
  nums |>.toList.mergeSort (f ·) |>.take 3 |>.foldl (· * ·.1) 1

def part1 (nums : ContainerMap) : Nat :=
  solve (·.2 ≥ ·.2) nums

def part2 (nums : ContainerMap) : Nat :=
  solve (·.2 ≤ ·.2) nums

end Day01

def main : IO Unit := do
  let input ← IO.FS.readFile "../../input/day01"
  let nums := Day01.buildMap (Day01.parse input)
  IO.println s!"{Day01.part1 nums}"
  IO.println s!"{Day01.part2 nums}"
