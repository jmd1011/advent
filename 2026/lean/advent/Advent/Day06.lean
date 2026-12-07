import Std.Data.HashMap
import Std.Data.HashSet

def input_sample := include_str "../../../input/day06_sample"
def input_sample2 := include_str "../../../input/day06_sample2"
def input := include_str "../../../input/day06"

namespace Day06

abbrev Graph : Type := Std.HashMap Nat (Std.HashSet Nat)
abbrev Line : Type := Nat × (List Nat)

def parse (input : String) : Graph :=
  let lines := input.splitOn "\n" |>.map (·.trimAscii.toString)|>.map (λ line =>
    let parts := line.splitOn "-"

    let key := parts.head!.toNat!
    let vs := parts.drop 1 |>.head!|>.splitOn "," |>.map (·.toNat!)
    (key, vs)
  )

  lines.foldl (λ acc (key, vs) =>
    let cur := acc.getD key {}
    let updated := cur.insertMany vs
    let nGraph := acc.insert key updated
    vs.foldl (λ acc' v =>
      let vCur := acc.getD v {}
      acc'.insert v (vCur.insert key)
    ) nGraph
  ) {}

-- Derp: Did a DFS first
def step (stepsLeft cur : Nat)
         (graph : Graph)
         (seen : Std.HashSet Nat) : Std.HashSet Nat :=
  match stepsLeft with
  | 0 => seen
  | Nat.succ stepsLeft' =>
    let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
    let nSeen := seen.insertMany neighbors
    neighbors.foldl (λ acc neighbor => step stepsLeft' neighbor graph acc) nSeen

partial def step' (graph : Graph)
          (seen : Std.HashSet Nat)
          (queue : List (Nat × Nat)) : Std.HashSet Nat :=
  match queue with
  | [] => seen
  | (cur, stepsLeft) :: rest => match stepsLeft with
    | 0 => seen
    | Nat.succ stepsLeft' =>
      let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
      let nSeen := seen.insertMany neighbors
      step' graph nSeen (rest ++ neighbors.map (·, stepsLeft'))

partial def Δsteps
            (graph : Graph)
            (seen : Std.HashSet Nat)
            (queue : List (Nat × Nat)) : Std.HashSet Nat :=
  match queue with
  | [] => ∅
  | (cur, stepsLeft) :: rest => match stepsLeft with
    | 0 => {cur} ∪ (Δsteps graph seen rest)
    | Nat.succ stepsLeft' =>
      let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
      let nSeen := seen.insertMany neighbors
      Δsteps graph nSeen (rest ++ neighbors.map (·, stepsLeft'))


partial def find (target : Nat)
         (graph : Graph)
         (seen : Std.HashSet Nat)
         (queue : List (Nat × Nat)) : Nat :=
  match queue with
  | [] => 0
  | (cur, stepsTaken) :: rest =>
    if cur == target then
      stepsTaken
    else
      let neighbors := graph[cur]!.toList.filter (!seen.contains ·)
      let nSeen := seen.insertMany neighbors
      find target graph nSeen (rest ++ neighbors.map (·, stepsTaken + 1))

def getCorners (graph : Graph) : List Nat :=
  graph.filter (λ _ vs => vs.size == 2) |>.toList.map (·.1)

def part1 (graph : Graph) : Nat :=
  -- Get all 4 corners. Take size of graph - 1 and go that many steps from each
  -- corner. There will be 5 places that all 4 places can reach: the corners
  -- and the middle.
  let corners := getCorners graph
  let N := graph.size.sqrt - 1
  let test' := corners.map λ corner => step' graph {corner} [(corner, N)]

  let res := match test' with
  | [] => ∅
  | fst :: rest => rest.foldl (· ∩ ·) fst

  let test' := res.toList.filter (!corners.contains ·)
  test'.head!

def getClosestCorner (Δcorners : List (Nat × Nat)) : Nat × Nat :=
  let Δcorner := Δcorners.head!
  let rest := Δcorners.tail
  let closest := rest.foldl (λ acc Δcorner' => if Δcorner'.2 < acc.2 then Δcorner' else acc) Δcorner
  closest

def part2 (graph : Graph) : String :=
  -- The light with ID 1 goes at coordinates 47,30.
  -- The light with ID 2 goes at coordinates 29,59.
  -- The light with ID 3 goes at coordinates 56,35.

  -- Find all 4 corners and the middle. Calculate the distance from 1, 2, 3 to
  -- each corner. Figure out which corners are opposite from each other (not in
  -- `seen` in part1, or biggest difference between the distances to corners).
  -- 2 is 22,29 (51) from 1. 2 is 27,24 (51) from 3. That's annoying.
  -- 2 is closest to the top left corner (of the three points).
  -- Find the corner that 2 is the closest to and that is the top left.

  -- 1 is 51 from 2. 1 is 11,5 (6) from 3. That's better.
  -- 3 is closest to the top right corner (of the three points).
  -- Find the corner that 3 is the closest to and that is the top right.

  -- Set top left corner to (0,0) and top right corner to (0,N-1). Should be
  -- able to then determine 2's coordinates by calculating distance from both.
  -- Then just shift everything accordingly?

  -- May need this:
  -- Find 2026 from the top left corner and the top right corner. It'll give
  -- flat distances N and N' but we can triangulate that because it's a 2D space
  -- (I think). For example, in the original example, 1 is 4 from 2 but 1 from
  -- 4. We know that the middle is 2 from both of them, so if it gets equally
  -- farther from the middle, it must be straight down from the middle. If it
  -- gets closer to only one of them, it must have moved diagonally towards that
  -- corner (13->9 in the 5x5). If it gets farther from both but not equally,
  -- it must be diagonally away from whichever one has the larger Δ
  -- (13->17 away from 5 would be Δ+2 but would be Δ0 from 1).
  -- Actually maybe I need to work out the Δ from points 2 and 3 instead of from
  -- the corners because I don't know the coords of the corners... I suppose I
  -- can triangulate the corners just like I can triangulate 2026?

  -- Find top left corner from 2. Find top right corner from 3.

  let corners := getCorners graph
  let Δ2s : Std.HashMap Nat Nat :=
    corners.foldl (λ acc corner => acc.insert corner (find corner graph {2} [(2, 0)])) {}

  let Δ3s : Std.HashMap Nat Nat :=
    corners.foldl (λ acc corner => acc.insert corner (find corner graph {3} [(3, 0)])) {}

  let N := graph.size.sqrt - 1

  dbg_trace s!"Δ2 = {Δ2s.toList}"
  dbg_trace s!"Δ3 = {Δ3s.toList}"

  -- top left is closest to 2, top right is closest to 3
  let (topLeft, Δ2_topLeft) := getClosestCorner Δ2s.toList
  let (topRight, _Δ3) := getClosestCorner Δ3s.toList

  let Δ2_topRight := find topRight graph {2} [(2, 0)]

  let Δ1 := Δ2_topLeft
  let Δ2 := Δ2_topRight

  dbg_trace s!"topLeft: {topLeft}, 2 -> {topLeft} = {Δ1}"
  dbg_trace s!"topRight: {topRight}, 2 -> {topRight} = {Δ2}"

  let test := (Δ1 + Δ2 - N)
  dbg_trace s!"test = {test}"

  let Δy := (Δ1 + Δ2 - N) / 2
  dbg_trace s!"Δy = {Δy}"

  let _coord1 := (47, 30)
  let coord2 := (29, 59)
  let coord3 := (56, 35)

  let topLeftCoord := (coord2.1 - (Δ1 - Δy), coord2.2 + Δy)
  let topRightCoord := (coord2.1 + (Δ2 - Δy), coord2.2 + Δy)

  dbg_trace s!"N: {N}, TL: {topLeftCoord}, TR: {topRightCoord}"

  -- let Δ7_1 := find 1 graph {7} [(7, 0)]
  -- let Δ7_5 := find 5 graph {7} [(7, 0)]
  -- dbg_trace s!"Δ1_2 = {Δ7_1}"
  -- dbg_trace s!"Δ1_4 = {Δ7_5}"

  -- let Δ7_1_away_from_1 := Δsteps graph {1} [(1, Δ7_1)]
  -- let Δ7_5_away_from_5 := Δsteps graph {5} [(5, Δ7_5)]

  -- dbg_trace s!"{Δ7_1} from 1: {Δ7_1_away_from_1.toList}"
  -- dbg_trace s!"{Δ7_5} from 5: {Δ7_5_away_from_5.toList}"

  -- let only_1 := Δ7_1_away_from_1 ∩ Δ7_5_away_from_5

  -- dbg_trace s!"only_1: {only_1.toList}"

  s!"{Δ2_topLeft}"

    -- Find 2026 from 2 and 3.

end Day06

-- #eval Day06.parse input_sample
-- #eval Day06.getCorners (Day06.parse input_sample)

#eval Day06.part1 (Day06.parse input_sample)
#eval Day06.part1 (Day06.parse input_sample2)
#eval Day06.part1 (Day06.parse input)

#guard Day06.part1 (Day06.parse input_sample) == 6
#guard Day06.part1 (Day06.parse input_sample2) == 13
#guard Day06.part1 (Day06.parse input) == 1360

#eval Day06.part2 (Day06.parse input)
