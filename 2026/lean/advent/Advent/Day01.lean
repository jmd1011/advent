import Std.Data.HashMap

open Std

def input : String := include_str "../../../input/day01"
def input_sample : String := include_str "../../../input/day01_sample"

namespace Day01

abbrev ContainerMap := HashMap Nat Nat

def buildMap (nums : List Nat) : HashMap Nat Nat :=
  nums.foldl (fun res num => res.insert num (res.getD num 0 + 1)) {}

def parse (input : String) : ContainerMap :=
  buildMap (input.splitOn "\n" |>.filterMap (·.trimAscii.toNat?))

def solve (f : Nat × Nat -> Nat × Nat -> Bool) (nums : ContainerMap) : Nat :=
  nums |>.toList.mergeSort (f ·) |>.take 3 |>.foldl (· * ·.1) 1

def part1 (nums : ContainerMap) : Nat :=
  solve (·.2 ≥ ·.2) nums

def part2 (nums : ContainerMap) : Nat :=
  solve (·.2 ≤ ·.2) nums

end Day01

def main : IO Unit := do
  let nums := Day01.parse input
  IO.println s!"{Day01.part1 nums}"
  IO.println s!"{Day01.part2 nums}"

#guard Day01.part1 (Day01.parse input_sample) == 186276
#guard Day01.part2 (Day01.parse input_sample) == 193050
#guard Day01.part1 (Day01.parse input) == 294403265
#guard Day01.part2 (Day01.parse input) == 27766011
