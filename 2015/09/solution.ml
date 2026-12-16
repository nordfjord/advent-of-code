open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

let lines =
  In_channel.input_lines stdin
  |> List.map ~f:(fun s ->
    match String.split ~on:' ' s with
    | [ a; _; b; _; n ] -> (a, b, Int.of_string n)
    | _ -> failwith "Invalid input")
  |> List.to_array

let cities =
  let set = Hash_set.create (module String) in
  Array.iter lines ~f:(fun (a, b, _) ->
    Hash_set.add set a;
    Hash_set.add set b);
  Hash_set.to_array set

let distances =
  let len = Array.length cities in
  let dist =
    Array.init len ~f:(fun i ->
      Array.init len ~f:(fun j ->
        if i = j
        then 0
        else (
          let citya = cities.(i) in
          let cityb = cities.(j) in
          let distances =
            Array.find_map lines ~f:(fun (a, b, distance) ->
              if String.((a = citya && b = cityb) || (a = cityb && b = citya))
              then Some distance
              else None)
          in
          Option.value distances ~default:Int.max_value)))
  in
  dist

let rec dfs start unvisited distance ~f ~init =
  if Set.is_empty unvisited
  then distance
  else
    Set.fold unvisited ~init ~f:(fun acc city ->
      let distance = distance + distances.(start).(city) in
      let new_unvisited = Set.remove unvisited city in
      let dist = dfs ~f ~init city new_unvisited distance in
      f acc dist)

let unvisited =
  Set.of_increasing_iterator_unchecked
    (module Int)
    ~len:(Array.length cities)
    ~f:(fun i -> i)

let rec find_distance acc i ~f ~init =
  if i = Array.length cities
  then acc
  else (
    let unvisited = Set.remove unvisited i in
    let distance = dfs ~f:min ~init:Int.max_value i unvisited 0 in
    find_distance ~f ~init (min acc distance) (i + 1))

let part1 () = find_distance ~f:min ~init:Int.max_value 0 0
let part2 () = find_distance ~f:max ~init:0 0 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
