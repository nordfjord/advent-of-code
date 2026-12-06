open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Coord = struct
  type t = int * int [@@deriving sexp, hash, equal, compare]

  let ( = ) = equal
end

let graph =
  let tbl = Hashtbl.create (module Int) in
  List.iter lines ~f:(fun line ->
    match String.split line ~on:'-' with
    | [ from; tos ] ->
      let tos = String.split tos ~on:',' in
      let from = Int.of_string from in
      List.iter tos ~f:(fun to_ ->
        let to_ = Int.of_string to_ in
        Hashtbl.add_multi tbl ~key:from ~data:to_;
        Hashtbl.add_multi tbl ~key:to_ ~data:from)
    | _ -> raise_s (String.sexp_of_t "WTF"));
  tbl

let distances graph start =
  let distances = Hashtbl.create (module Int) in
  let q = Queue.create () in
  Hashtbl.set distances ~key:start ~data:0;
  Queue.enqueue q (0, start);
  while not (Queue.is_empty q) do
    let dist, v = Queue.dequeue_exn q in
    List.iter (Hashtbl.find_multi graph v) ~f:(fun u ->
      if not (Hashtbl.mem distances u)
      then (
        let dist = dist + 1 in
        Hashtbl.set distances ~key:u ~data:dist;
        Queue.enqueue q (dist, u)))
  done;
  distances

let corners graph =
  Hashtbl.fold graph ~init:[] ~f:(fun ~key ~data acc ->
    if List.length data = 2 then key :: acc else acc)

let locate graph vertex =
  let side = 40 in
  let corners = List.map (corners graph) ~f:(fun v -> (v, distances graph v)) in
  let adjacent_pairs =
    List.cartesian_product corners corners
    |> List.filter ~f:(fun ((_, from_a), (b, _)) -> Hashtbl.find_exn from_a b = side)
  in
  let location =
    List.find_map adjacent_pairs ~f:(fun ((_, from_a), (_, from_b)) ->
      (* given two coordinates in a perfecly square grid the distance from
         a corner to a node in the graph is also the manhattan distance from the
         corner to the node on the grid. *)
      let position v =
        let da = Hashtbl.find_exn from_a v in
        let db = Hashtbl.find_exn from_b v in
        let col = (da - db + side) / 2 in
        (col, da - col)
      in
      let col1, row1 = position 1 in
      (* find the offset by subtracting the found col and row for ID 1
         from the expected coordinates *)
      let dx, dy = (47 - col1, 30 - row1) in
      let coordinates v =
        let col, row = position v in
        (col + dx, row + dy)
      in
      if Coord.(coordinates 2 = (29, 59) && coordinates 3 = (56, 35))
      then Some (coordinates vertex)
      else None)
  in
  match location with
  | Some coordinates -> coordinates
  | None -> failwith "No grid orientation matches the reference coordinates"

let part1 () =
  let distances = corners graph |> List.map ~f:(fun v -> distances graph v) in
  Hashtbl.keys graph
  |> List.find_map_exn ~f:(fun v ->
    List.all_equal distances ~equal:(fun a b ->
      Hashtbl.find_exn a v = Hashtbl.find_exn b v)
    |> Option.map ~f:(fun _ -> v))

let part2 () = locate graph 2026

let () =
  let p1, p1t = Prelude.Performance.time part1 in
  let (x, y), p2t = Prelude.Performance.time part2 in
  printf "Part 1: %d (%.3f ms)\n" p1 (Int63.to_float p1t /. 1_000_000.);
  printf "Part 2: (%d, %d) (%.3f ms)\n" x y (Int63.to_float p2t /. 1_000_000.);
  printf "Execution time: %.3f ms\n" (sw ())
