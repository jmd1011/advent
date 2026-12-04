import Std.Data.Iterators

open Std.Iterators

def input : String := include_str "../../../input/day04"
def input_sample : String := include_str "../../../input/day04_sample"
def input_sample2 : String := include_str "../../../input/day04_sample2"

namespace Day04

abbrev Seq : Type := List Char

def parse (input : String) : List Seq :=
  input.splitOn "\n" |>.map (·.trimAscii.toString) |>.map (·.toList)

-- Fin gives you free modular arithmetic!
def isValid (pattern target : Seq) (pos : Fin pattern.length) : Bool :=
  have : NeZero pattern.length := ⟨Nat.ne_of_gt pos.pos⟩

  match target with
  | [] => true
  | '?' :: ts => isValid pattern ts (pos + 1)
  | t :: ts =>
    if pattern[pos] == '?' then
      isValid (pattern.set pos t) ts ((pos + 1).cast (by simp))
    else
      t == pattern[pos] && isValid pattern ts (pos + 1)

def findShortestSubseq (target : Seq) (pos : Nat) : Nat :=
  if pos ≥ target.length then
    target.length
  else
    if h : 0 < (target.take pos).length then
      if isValid (target.take pos) target ⟨0, h⟩ then
        pos
      else
        findShortestSubseq target (pos + 1)
    else
      0

def part1 (seqs : List Seq) : Nat :=
  seqs.map (findShortestSubseq · 1) |>.sum

def part2 (seqs : List Seq) : Nat :=
  findShortestSubseq seqs.flatten 1

end Day04

def main : IO Unit := do
  IO.println s!"{Day04.part1 (Day04.parse input)}"
  IO.println s!"{Day04.part2 (Day04.parse input)}"

#guard Day04.part1 (Day04.parse "rgbrgbrgbr") == 3
#guard Day04.part1 (Day04.parse "?rv") == 2
#guard Day04.part1 (Day04.parse "o??v???y") == 5
#guard Day04.part1 (Day04.parse "??bg?v??") == 4
#guard Day04.part1 (Day04.parse "??b?????") == 1
#guard Day04.part1 (Day04.parse "???") == 1

#guard Day04.part1 (Day04.parse input_sample) == 16
#guard Day04.part1 (Day04.parse input) == 7897

#guard Day04.part2 (Day04.parse input_sample2) == 16
#guard Day04.part2 (Day04.parse input) == 1589
