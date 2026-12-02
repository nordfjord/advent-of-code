open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let input = In_channel.input_line_exn stdin
let order = "roygbv"

let idx =
  String.foldi
    order
    ~init:(Hashtbl.create (module Char))
    ~f:(fun i tbl c ->
      Hashtbl.set tbl ~key:c ~data:i;
      tbl)

let distance curr next =
  if Char.(curr = next)
  then 6
  else (
    let curridx = Hashtbl.find_exn idx curr in
    let nextidx = Hashtbl.find_exn idx next in
    (nextidx - curridx) % 6)

let part1 () =
  String.fold input ~init:('r', 0) ~f:(fun (w, steps) next ->
    (next, steps + distance w next))
  |> snd

let part2 () =
  let counts = Hashtbl.create (module Char) in
  let get c = Hashtbl.find_or_add counts c ~default:(fun _ -> 0) in
  let decr c =
    Hashtbl.update counts c ~f:(function
      | Some x -> x - 1
      | None -> 0)
  in
  String.iter
    input
    ~f:
      (Hashtbl.update counts ~f:(function
         | Some x -> x + 1
         | None -> 1));
  Sequence.range 0 (String.length input)
  |> Sequence.fold ~init:('r', 0) ~f:(fun (curr, steps) _ ->
    if get curr > 0
    then (
      decr curr;
      (curr, steps + 6))
    else (
      let next, dist =
        String.fold order ~init:(curr, 0) ~f:(fun (next, steps) check ->
          let dist = distance curr check in
          if dist > steps && Char.(check <> curr) then (check, dist) else (next, steps))
      in
      decr next;
      (next, steps + dist)))
  |> snd

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
