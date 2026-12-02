import Std.Data.HashMap

open Std

def input : String := include_str "../../../input/day01"
def input_sample : String := include_str "../../../input/day01_sample"

namespace Day01

abbrev ContainerMap := HashMap Nat Nat
abbrev Comp := Nat × Nat → Nat × Nat → Bool

def CompareList (α : Type) (_ : α -> α -> Bool) : Type := List α
abbrev CompList (f : Comp) : Type := CompareList (Nat × Nat) f
abbrev MaxList : Type := CompList (λ a b => a.2 ≥ b.2)
abbrev MinList : Type := CompList (λ a b => a.2 ≤ b.2)

def NoTie34 : List (Nat × Nat) → Prop
  | _ :: _ :: c :: d :: _ => c.2 ≠ d.2
  | _ => True

structure NoTie34_List (f : Comp) where
  list : CompList f
  noTie : NoTie34 list

instance : (xs : List (Nat × Nat)) -> Decidable (NoTie34 xs)
  | _ :: _ :: c :: d :: _ => inferInstanceAs (Decidable (c.2 ≠ d.2))
  | [] | [_] | [_, _] | [_, _, _] => isTrue trivial

def check {f : Comp} (xs : CompList f) : Option (NoTie34_List f) :=
  let plain : List (Nat × Nat) := xs
  if h : NoTie34 plain then some ⟨xs, h⟩ else none

def countInto (m : ContainerMap) (xs : List Nat) : ContainerMap :=
  xs.foldl (λ res num => res.insert num (res.getD num 0 + 1)) m

def countMap (xs : List Nat) : ContainerMap :=
  countInto {} xs

def buildList {f : Comp} (xs : List Nat) : CompList f :=
  countMap xs |>.toList.mergeSort f

def CompareList.toList {α : Type} {f : α → α → Bool} (xs : CompareList α f) :
  List α := xs

def parse {f : Comp} (input : String) : CompList f :=
  buildList (input.splitOn "\n" |>.filterMap (·.trimAscii.toNat?))

def solve {f : Comp} (xs : CompList f) : Nat :=
  xs.take 3 |>.foldl (· * ·.1) 1

def part1 (xs : MaxList) : Nat := solve xs
def part2 (xs : MinList) : Nat := solve xs

def part1Checked (xs : NoTie34_List (λ a b => a.2 ≥ b.2)) : Nat := solve xs.list
#eval (check (parse input : MaxList)).map part1Checked   -- some 294403265

def part2Checked (xs : NoTie34_List (λ a b => a.2 ≤ b.2)) : Nat := solve xs.list
#eval (check (parse input : MinList)).map part2Checked   -- some 27766011

end Day01

def main : IO Unit := do
  match Day01.check (Day01.parse input : Day01.MaxList) with
  | some xs => IO.println s!"{Day01.part1Checked xs}"
  | none => IO.println "part 1: invalid input"
  match Day01.check (Day01.parse input : Day01.MinList) with
  | some xs => IO.println s!"{Day01.part2Checked xs}"
  | none => IO.println "part 2: invalid input"

#guard Day01.part1 (Day01.parse input_sample) == 186276
#guard Day01.part2 (Day01.parse input_sample) == 193050
#guard Day01.part1 (Day01.parse input) == 294403265
#guard Day01.part2 (Day01.parse input) == 27766011
#guard (Day01.check (Day01.parse input : Day01.MaxList)).isSome
#guard (Day01.check (Day01.parse input : Day01.MinList)).isSome
