open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let liftsnd f a b = f (snd a) (snd b)
let lines = In_channel.input_lines stdin |> List.map ~f:Int.of_string

let optincr = function
  | None -> 1
  | Some x -> x + 1

let solution cmp =
  lines
  |> List.fold ~init:(Map.empty (module Int)) ~f:(Map.update ~f:optincr)
  |> Map.to_alist
  |> List.sort ~compare:(liftsnd cmp)
  |> Fn.flip List.take 3
  |> List.map ~f:fst
  |> List.fold ~init:1 ~f:( * )

let part1 _ = solution (Fn.flip Int.compare)
let part2 _ = solution Int.compare

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
