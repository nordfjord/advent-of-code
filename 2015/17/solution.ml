open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let container_sizes = In_channel.input_lines stdin |> List.map ~f:Int.of_string

let rec subsequences : 'a list -> 'a list Sequence.t = function
  | [] -> Sequence.singleton []
  | x :: xs ->
    let rest = subsequences xs in
    Sequence.append rest (Sequence.map rest ~f:(fun ys -> x :: ys))

let value_of xs = List.sum (module Int) xs ~f:Fn.id

let find_combinations n =
  subsequences container_sizes |> Sequence.count ~f:(fun xs -> value_of xs = n)

let part1 () = find_combinations 150

let find_min n =
  subsequences container_sizes
  |> Sequence.fold ~init:(Int.max_value, 0) ~f:(fun (size, count) xs ->
    if value_of xs <> n
    then (size, count)
    else (
      let size' = List.length xs in
      if size' < size
      then (size', 1)
      else if size' = size
      then (size, count + 1)
      else (size, count)))
  |> snd

let part2 () = find_min 150

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
