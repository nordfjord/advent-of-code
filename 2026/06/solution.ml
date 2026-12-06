open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let connections =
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

let eccentricity graph start =
  let max_dist = ref (-1) in
  let seen = Hash_set.create (module Int) in
  let q = Queue.create () in
  Hash_set.add seen start;
  Queue.enqueue q (0, start);
  while not (Queue.is_empty q) do
    let dist, v = Queue.dequeue_exn q in
    List.iter (Hashtbl.find_multi graph v) ~f:(fun u ->
      if not (Hash_set.mem seen u)
      then (
        Hash_set.add seen u;
        let dist = dist + 1 in
        if dist > !max_dist then max_dist := dist;
        Queue.enqueue q (dist, u)))
  done;
  !max_dist

let center graph =
  let best = ref Int.max_value in
  let centers = ref [] in
  Hashtbl.iter_keys graph ~f:(fun v ->
    let e = eccentricity graph v in
    if e < !best
    then (
      best := e;
      centers := [ v ])
    else if e = !best
    then centers := v :: !centers);
  List.rev !centers

let part1 () =
  match center connections with
  | [ v ] -> v
  | _ -> raise_s (String.sexp_of_t "WTF")

let part2 () = 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
