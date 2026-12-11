def input_sample := include_str "../../../input/day11_sample"
def input := include_str "../../../input/day11"

namespace Day11

structure Interval where
  min : Option Int
  max : Option Int
  count : Nat
  deriving Repr

def Interval.contains (interval : Interval) (i : Int) : Bool :=
  interval.min.all (· ≤ i) && interval.max.all (· ≥ i)

def Interval.split (i : Interval) (y : Int) : Option Interval × Option Interval :=
  let below :=
    if i.min.all (· < y) then
      some { i with max := some (i.max.elim (y - 1) (Min.min · (y - 1))) }
    else none
  let above :=
    if i.max.all (· ≥ y) then
      some { i with min := some (i.min.elim y (Max.max · y)) }
    else none
  (below, above)

structure Step where
  -- Start of this step.
  pos : Int
  -- How many overlaps there are here.
  step : Int
  deriving Repr

def Interval.steps (interval : Interval) : List Step :=
  let count : Int := interval.count
  [
    interval.min.map λ min => ⟨min, count⟩,
    interval.max.map λ max => ⟨max + 1, -count⟩
  ].reduceOption

def merge (intervals : List Interval) : List Interval :=
  let startingCount : Int := intervals.filter (·.min.isNone) |>.map (·.count) |>.sum
  let steps := intervals.flatMap (·.steps) |>.mergeSort (·.pos ≤ ·.pos)

  let (lastPos, lastCount, intervals) := steps.foldl (init := (none, startingCount, []))
    λ (curStart, curCount, acc) ⟨pos, count⟩ =>
      if curStart == some pos || curCount ≤ 0 then
        (pos, curCount + count, acc)
      else
        -- Hit the point where we need to generate an interval. It has
        -- min := curStart, max := pos - 1, count := curCount. Then continue to
        -- fold with curStart := pos, count := curCount + count
        let interval :=
          { min := curStart, max := some (pos - 1), count := curCount.toNat }
        (pos, curCount + count, interval :: acc)

  let intervals := if lastCount > 0 then ({ min := lastPos, max := none, count := lastCount.toNat } :: intervals) else intervals
  intervals.reverse

inductive Comparator where
  | gt (x : Int)
  | lt (x : Int)
  deriving Inhabited, Repr

def Comparator.eval : Comparator → Int → Bool
  | .gt x, acc => acc > x
  | .lt x, acc => acc < x

inductive Instr where
  | plus (x : Int)
  | minus (x : Int)
  | cond (i : Instr) (comp: Comparator)
  deriving Inhabited, Repr

def Instr.eval : Instr → Int → Int
  | .plus x, acc => acc + x
  | .minus x, acc => x - acc
  | .cond i' comp, acc => if comp.eval acc then i'.eval acc else acc

def Instr.evalInterval (i : Instr) (intervals : List Interval) : List Interval :=
  intervals.flatMap λ interval =>
    match i with
    | .plus _ =>
          [{
            interval with
              min := interval.min.map i.eval
              max := interval.max.map i.eval
          }]
    | .minus _ =>
        [{
          interval with
            -- These swap!
            min := interval.max.map i.eval
            max := interval.min.map i.eval
        }]
    | .cond i' comp =>
      -- When we have a cond, we need to split the interval at comp.x (+ 1)
      match comp with
      | .gt x =>
        -- split x + 1 because split will split AT that value
        let (lower, upper) := interval.split (x + 1)
        -- Checking >, so we only need to eval upper
        lower.toList ++ i'.evalInterval upper.toList
      | .lt x =>
        let (lower, upper) := interval.split x
        i'.evalInterval lower.toList ++ upper.toList

def Instr.parseOptionalCond (i : Instr) (input : List String) : Instr :=
  match input with
  | ["if", "acc", "<", x] => .cond i (.lt x.toInt!)
  | ["if", "acc", ">", x] => .cond i (.gt x.toInt!)
  | [] => i
  | _ => panic! s!"malformed input"

def Instr.ofString (input : String) : Instr :=
  match input.splitOn " " with
  | "acc" :: "+" :: x :: rest => parseOptionalCond (.plus x.toInt!) rest
  | x :: "-" :: "acc" :: rest => parseOptionalCond (.minus x.toInt!) rest
  | s => panic! s!"malformed input: {s}"

def parse (input : String) : List Instr :=
  input.splitOn "\n" |>.map λ line => .ofString (line.drop "acc = ".length |>.toString)

def part1 (instrs : List Instr) : Int :=
  instrs.foldl (init := 2026) λ acc i => i.eval acc

def part2 (instrs : List Instr) : Int :=
  let intervals := instrs.foldl (init := [⟨none, none, 1⟩]) λ intervals i => merge (i.evalInterval intervals)
  match intervals.find? (Interval.contains · 2026) with
  | none => 0
  | some interval => interval.count

end Day11

def main : IO Unit := do
  IO.println s!"{Day11.part1 (Day11.parse input)}"
  IO.println s!"{Day11.part2 (Day11.parse input)}"

#guard Day11.part1 (Day11.parse input_sample) == 3545
#guard Day11.part1 (Day11.parse input) == 14666648

#guard Day11.part2 (Day11.parse input_sample) == 40
#guard Day11.part2 (Day11.parse input) == 242697312013440
