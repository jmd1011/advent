def input_sample := include_str "../../../input/day11_sample"
def input := include_str "../../../input/day11"

namespace Day11

inductive Comparator where
  | gt (x : Int)
  | lt (x : Int)
  deriving Inhabited, Repr

def Comparator.eval : Comparator → Int → Bool
  | .gt x => λ acc => acc > x
  | .lt x => λ acc => acc < x

inductive Instr where
  | plus (x : Int)
  | minus (x : Int)
  | cond (i : Instr) (comp: Comparator)
  deriving Inhabited, Repr

def Instr.eval : Instr → Int → Int
  | .plus x => λ acc => acc + x
  | .minus x => λ acc => x - acc
  | .cond i' comp => λ acc => if comp.eval acc then i'.eval acc else acc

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
  | s => panic s!"malformed input: {s}"

def parse (input : String) : List Instr :=
  input.splitOn "\n" |>.map λ line => .ofString (line.drop 6 |>.toString)

def part1 (instrs : List Instr) : Int :=
  instrs.foldl (init := 2026) λ acc i => i.eval acc

end Day11

#eval Day11.Instr.ofString "acc + 48 if acc < 460"
#eval Day11.part1 (Day11.parse input_sample)
#eval Day11.part1 (Day11.parse input)
