import Std.Data.HashMap

open Std

def input : String := include_str "../../../input/day01"
def input_sample : String := include_str "../../../input/day01_sample"

namespace Day01

abbrev ContainerMap := HashMap Nat Nat
abbrev Comp := Nat × Nat → Nat × Nat → Bool

def CompareList (α : Type) (_ : α -> α -> Bool) : Type := List α
abbrev MaxList : Type := CompareList (Nat × Nat) (λ a b => a.2 ≥ b.2)
abbrev MinList : Type := CompareList (Nat × Nat) (λ a b => a.2 ≤ b.2)
abbrev CompList (f : Comp) : Type := CompareList (Nat × Nat) f

def buildList {f : Comp} (nums : List Nat) : CompList f :=
  nums.foldl (λ res num => res.insert num (res.getD num 0 + 1)) ({} : ContainerMap)
    |>.toList.mergeSort f

def parse {f : Comp} (input : String) : CompList f :=
  buildList (input.splitOn "\n" |>.filterMap (·.trimAscii.toNat?))

def solve {f : Comp} (nums : CompList f) : Nat :=
  nums.take 3 |>.foldl (· * ·.1) 1

def part1 (nums : MaxList) : Nat := solve nums
def part2 (nums : MinList) : Nat := solve nums

end Day01

def main : IO Unit := do
  IO.println s!"{Day01.part1 (Day01.parse input)}"
  IO.println s!"{Day01.part2 (Day01.parse input)}"

#guard Day01.part1 (Day01.parse input_sample) == 186276
#guard Day01.part2 (Day01.parse input_sample) == 193050
#guard Day01.part1 (Day01.parse input) == 294403265
#guard Day01.part2 (Day01.parse input) == 27766011
