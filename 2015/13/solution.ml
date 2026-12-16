open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let parse s =
  match String.split ~on:' ' s with
  | [ a; _; "gain"; x; _; _; _; _; _; _; b ] ->
    (a, String.drop_suffix b 1, Int.of_string x)
  | [ a; _; "lose"; x; _; _; _; _; _; _; b ] ->
    (a, String.drop_suffix b 1, -Int.of_string x)
  | _ -> failwith "Invalid input"

let people, distances =
  let xs = List.map lines ~f:parse in
  let people =
    List.concat_map xs ~f:(fun (a, b, _) -> [ a; b ])
    |> Set.of_list (module String)
    |> Set.to_array
  in
  let find p =
    Array.binary_search people ~compare:String.compare `First_equal_to p
    |> Option.value_exn
  in
  let distances =
    Array.make_matrix ~dimx:(Array.length people) ~dimy:(Array.length people) 0
  in
  let defs = Array.of_list xs in
  for i = 0 to Array.length defs - 1 do
    let a, b, dist = defs.(i) in
    let aidx = find a in
    let bidx = find b in
    distances.(aidx).(bidx) <- dist
  done;
  for i = 0 to Array.length people - 1 do
    distances.(i).(i) <- 0
  done;
  (people, distances)

let me = Array.length people
let weight a b = if a = me || b = me then 0 else distances.(a).(b) + distances.(b).(a)

let rec dfs origin current unvisited distance =
  if Set.is_empty unvisited
  then distance + weight current origin
  else
    Set.fold unvisited ~init:Int.min_value ~f:(fun acc person ->
      let distance = distance + weight current person in
      let new_unvisited = Set.remove unvisited person in
      let dist = dfs origin person new_unvisited distance in
      max acc dist)

let part1 () =
  let unvisited =
    Set.of_increasing_iterator_unchecked
      (module Int)
      ~len:(Array.length people)
      ~f:(fun i -> i)
  in
  let unvisited = Set.remove unvisited 0 in
  dfs 0 0 unvisited 0

let part2 () =
  let unvisited =
    Set.of_increasing_iterator_unchecked
      (module Int)
      ~len:(Array.length people + 1)
      ~f:(fun i -> i)
  in
  let unvisited = Set.remove unvisited 0 in
  dfs 0 0 unvisited 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
