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
      && Char.(r.(y).(x) <> '#')
    then Some (nx, ny)
    else None)

module Coord = struct
  type t = int * int [@@deriving sexp, equal, compare, hash]
end

module CoordList = struct
  type t = (int * int) list [@@deriving sexp, equal, compare, hash]
end

let to_safety region =
  let robots =
    Array.foldi region ~init:[] ~f:(fun y acc line ->
      Array.foldi line ~init:acc ~f:(fun x acc c ->
        if Char.equal c '@' then (x, y) :: acc else acc))
  in
  let get (x, y) = region.(y).(x) in
  let aux robot =
    let q = Queue.create () in
    let visited = Hash_set.create (module Coord) in
    Queue.enqueue q (robot, 0);
    Hash_set.add visited robot;
    let result = ref 0 in
    while not (Queue.is_empty q) do
      let loc, cost = Queue.dequeue_exn q in
      if Char.(get loc = 'S')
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

let to_safety_broadcast region =
  let robots =
    Array.foldi region ~init:[] ~f:(fun y acc line ->
      Array.foldi line ~init:acc ~f:(fun x acc c ->
        if Char.equal c '@' then (x, y) :: acc else acc))
  in
  let get (x, y) = region.(y).(x) in
  let q = Queue.create () in
  let visited = Hash_set.create (module CoordList) in
  Queue.enqueue q (robots, 0);
  Hash_set.add visited robots;
  let result = ref 0 in
  while not (Queue.is_empty q) do
    let robots, cost = Queue.dequeue_exn q in
    if List.for_all robots ~f:(fun r -> Char.(get r = 'S'))
    then (
      result := cost;
      Queue.clear q)
    else
      List.iter directions ~f:(fun (dx, dy) ->
        let next =
          List.map robots ~f:(fun (x, y) ->
            let nx, ny = (x + dx, y + dy) in
            if Char.(get (nx, ny) <> '#') then (nx, ny) else (x, y))
        in
        if not (Hash_set.mem visited next)
        then (
          Hash_set.add visited next;
          Queue.enqueue q (next, cost + 1)))
  done;
  !result

let part1 () = List.fold regions ~init:1 ~f:(fun acc region -> acc * to_safety region)

module T = Domainslib.Task

let part2 () =
  let pool = T.setup_pool ~num_domains:(Domain.recommended_domain_count ()) () in
  let res =
    T.run pool (fun () ->
      List.mapi regions ~f:(fun i r ->
        T.async pool (fun () ->
          let res = to_safety_broadcast r in
          printf "region=%d cost=%d\n%!" i res;
          res))
      |> List.map ~f:(T.await pool)
      |> List.fold ~init:1 ~f:(fun acc x -> acc * x))
  in
  T.teardown_pool pool;
  res

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
