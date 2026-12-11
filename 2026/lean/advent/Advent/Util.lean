import Std.Data.HashMap
import Std.Data.HashSet
import Std.Data.TreeSet

namespace Util

structure Node (α : Type) where
  total : Nat
  cost : Nat
  state : α
  deriving Ord

-- Shortest distances from every `state` to nearest `source` in `sources`.
partial def distances {α : Type} [BEq α] [Hashable α]
  (next : α → List α) (sources : List α) : Std.HashMap α Nat :=
  step sources (.ofList (sources.map (·, 0))) 1
where
  step (frontier : List α) (dist : Std.HashMap α Nat) (d : Nat) : Std.HashMap α Nat :=
    if frontier.isEmpty then dist
    else
      let (frontier, dist) := frontier.foldl (init := ([], dist)) λ acc state =>
        (next state).foldl (init := acc) λ (frontier, dist) state' =>
          if state' ∈ dist then
            (frontier, dist)
          else
            (state' :: frontier, dist.insert state' d)
      step frontier dist (d + 1)

partial def bfs {α : Type} [BEq α] [Hashable α]
  (next : α → List α) (isGoal : α → Bool) (start : α) : Option Nat :=
  step [start] {start} 0
where
  step (frontier : List α) (seen : Std.HashSet α) (dist : Nat) : Option Nat :=
    if frontier.isEmpty then none
    else if frontier.any isGoal then some dist
    else
      let (frontier, seen) := frontier.foldl (init := ([], seen)) λ acc state =>
        (next state).foldl (init := acc) λ (frontier, seen) state' =>
          if state' ∈ seen then (frontier, seen) else (state' :: frontier, seen.insert state')
      step frontier seen (dist + 1)

partial def astar {α : Type} [BEq α] [Hashable α] [Ord α]
  (next : α → List α) (isGoal : α → Bool) (estimate : α → Nat) (start : α) : Option Nat :=
  step (({} : Std.TreeSet (Node α)).insert { total := estimate start, cost := 0, state := start }) {}
where
  step (queue : Std.TreeSet (Node α)) (done : Std.HashSet α) : Option Nat := do
    let node ← queue.min?
    let queue := queue.erase node
    if isGoal node.state then
      return node.cost
    else if node.state ∈ done then
      step queue done
    else
      let cost := node.cost + 1
      let queue := (next node.state).foldl (init := queue) λ queue state =>
        queue.insert { total := cost + estimate state, cost := cost, state := state }
      step queue (done.insert node.state)

end Util
