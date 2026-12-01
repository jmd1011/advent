import Std.Data.HashMap
import Batteries.Data.BinomialHeap

open Std
open Batteries

namespace Day01

def parse (input : String) : List Nat :=
  input.splitOn "\n" |>.filterMap (·.trimAscii.toNat?)

def buildHeap (f : Nat -> Nat -> Bool) (nums : List Nat) : BinomialHeap (Nat × Nat) (fun a b => f a.2 b.2) :=
  let freqs : HashMap Nat Nat :=
    nums.foldl (fun res num => res.insert num (res.getD num 0 + 1)) {}

  BinomialHeap.ofList _ freqs.toList

def solve (f : Nat -> Nat -> Bool) (nums : List Nat) : Nat :=
  ((buildHeap f nums).toList.take 3).foldl (· * ·.1) 1

def part1 (nums : List Nat) : Nat :=
  solve (· ≥ ·) nums

def part2 (nums : List Nat) : Nat :=
  solve (· ≤ ·) nums

end Day01

def main : IO Unit := do
  let input ← IO.FS.readFile "../../input/day01"
  let nums := Day01.parse input
  IO.println s!"{Day01.part1 nums}"
  IO.println s!"{Day01.part2 nums}"
