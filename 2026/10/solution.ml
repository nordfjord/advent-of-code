open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

let regions =
  In_channel.input_all stdin
  |> Str.split (Str.regexp_string "\n\n")
  |> List.map ~f:(fun s ->
    String.split_lines s |> List.to_array |> Array.map ~f:String.to_array)

let directions = [ (-1, 0); (1, 0); (0, -1); (0, 1) ]

let neighbors r (x, y) =
  List.filter_map directions ~f:(fun (dx, dy) ->
    let nx, ny = (x + dx, y + dy) in
    if
      0 <= nx
      && nx < Array.length r.(0)
      && 0 <= ny
      && ny < Array.length r
      && Char.(r.(ny).(nx) <> '#')
    then Some (nx, ny)
    else None)

let find_cells cell region =
  Array.foldi region ~init:[] ~f:(fun y acc line ->
    Array.foldi line ~init:acc ~f:(fun x acc c ->
      if Char.equal c cell then (x, y) :: acc else acc))

let find_robots = find_cells '@'

module Coord = struct
  type t = int * int [@@deriving sexp, equal, compare, hash]
end

module CoordList = struct
  type t = (int * int) list [@@deriving sexp, equal, compare, hash]
end

module SearchNode = struct
  (* f-score, g-score, robot positions *)
  type t = int * int * CoordList.t

  let compare ((x, _, _) : t) ((y, _, _) : t) = Int.compare x y
end

module Heap = Prelude.Heap

let to_safety region =
  let robots = find_robots region in
  let is_safe (x, y) = Char.equal region.(y).(x) 'S' in
  let aux robot =
    let q = Queue.create () in
    let visited = Hash_set.create (module Coord) in
    Queue.enqueue q (robot, 0);
    Hash_set.add visited robot;
    let result = ref 0 in
    while not (Queue.is_empty q) do
      let loc, cost = Queue.dequeue_exn q in
      if is_safe loc
      then (
        result := cost;
        Queue.clear q)
      else
        List.iter (neighbors region loc) ~f:(fun next ->
          if not (Hash_set.mem visited next)
          then (
            Hash_set.add visited next;
            Queue.enqueue q (next, cost + 1)))
    done;
    !result
  in
  List.sum (module Int) robots ~f:aux

let broadcast_move region (x, y) (dx, dy) =
  let nx, ny = (x + dx, y + dy) in
  if Char.(region.(ny).(nx) <> '#') then (nx, ny) else (x, y)

let distances_to_safety region =
  let distances = Hashtbl.create (module Coord) in
  let q = Queue.create () in
  List.iter (find_cells 'S' region) ~f:(fun pos ->
    Hashtbl.set distances ~key:pos ~data:0;
    Queue.enqueue q (pos, 0));
  while not (Queue.is_empty q) do
    let loc, cost = Queue.dequeue_exn q in
    List.iter directions ~f:(fun direction ->
      let next = broadcast_move region loc direction in
      if not (Hashtbl.mem distances next)
      then (
        Hashtbl.set distances ~key:next ~data:(cost + 1);
        Queue.enqueue q (next, cost + 1)))
  done;
  distances

let to_safety_broadcast region =
  let robots = find_robots region in
  let is_safety (x, y) = Char.equal region.(y).(x) 'S' in
  let distances = distances_to_safety region in
  let heuristic current =
    List.map current ~f:(Hashtbl.find_exn distances) |> List.fold ~init:0 ~f:Int.max
  in
  let open_set = Heap.create (module SearchNode) ~size:1024 () in
  let best_costs = Hashtbl.create (module CoordList) in
  Hashtbl.set best_costs ~key:robots ~data:0;
  Heap.add open_set (heuristic robots, 0, robots);
  let improves next cost =
    match Hashtbl.find best_costs next with
    | None -> true
    | Some best_cost -> cost < best_cost
  in
  let result = ref None in
  while Option.is_none !result && not (Heap.is_empty open_set) do
    let _, cost, current = Heap.pop_minimum open_set in
    if Poly.(Hashtbl.find best_costs current = Some cost)
    then
      if List.for_all current ~f:is_safety
      then result := Some cost
      else
        List.iter directions ~f:(fun direction ->
          let next =
            List.map current ~f:(fun robot -> broadcast_move region robot direction)
          in
          let next_cost = cost + 1 in
          if improves next next_cost
          then (
            Hashtbl.set best_costs ~key:next ~data:next_cost;
            Heap.add open_set (next_cost + heuristic next, next_cost, next)))
  done;
  Option.value_exn !result

open Domainslib

let pool = Task.setup_pool ~num_domains:(Domain.recommended_domain_count ()) ()
let async f x = Domainslib.Task.async pool (fun () -> f x)
let part1 () = List.map regions ~f:to_safety |> List.fold ~init:1 ~f:Int.( * )

let part2 () =
  List.map regions ~f:(async to_safety_broadcast)
  |> List.map ~f:(Task.await pool)
  |> List.fold ~init:1 ~f:Int.( * )

let () =
  Task.run pool
  @@ fun () ->
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ());
  Task.teardown_pool pool
