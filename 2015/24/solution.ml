open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let gifts = In_channel.input_lines stdin |> List.map ~f:Int.of_string

module State = struct
  type t =
    { qe : int
    ; sum : int
    ; count : int
    }
  [@@deriving sexp, compare, equal, hash]

  let empty = { qe = 1; sum = 0; count = 0 }

  let add item state =
    { qe = state.qe * item; sum = state.sum + item; count = state.count + 1 }
end

let search goal =
  let best = ref { State.empty with qe = Int.max_value; count = Int.max_value } in
  let is_best s =
    s.State.qe > 0 && (s.count < !best.count || (s.count = !best.count && s.qe < !best.qe))
  in
  let rec dfs (left : State.t) unvisited =
    if left.sum > goal || left.count > !best.count
    then ()
    else if left.sum = goal && is_best left
    then best := left
    else
      (* start with larger numbers; only consider smaller numbers next *)
      Set.fold_right unvisited ~init:() ~f:(fun i _ ->
        let remaining = Set.filter unvisited ~f:(fun j -> j < i) in
        dfs (State.add i left) remaining)
  in
  dfs State.empty (Set.of_list (module Int) gifts);
  !best.qe

let part1 () =
  let goal = List.sum (module Int) gifts ~f:Fn.id / 3 in
  search goal

let part2 () =
  let goal = List.sum (module Int) gifts ~f:Fn.id / 4 in
  search goal

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
