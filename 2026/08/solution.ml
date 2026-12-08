open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin |> List.to_array

let second_part s =
  Str.split (Str.regexp ": ") s |> Fn.flip List.nth 1 |> Option.value_exn

let seed = second_part lines.(0) |> String.to_array
let pw_start = second_part lines.(1) |> Int.of_string
let pw_length = second_part lines.(2) |> Int.of_string

let char_at =
  let seed_length = Array.length seed in
  (* x = k(k + 1) / 2
     solving  for k gives
     k = (sqrt(8k + 1) - 1) / 2 *)
  let rec inverse_triangular i =
    if i < seed_length
    then i
    else (
      let x = i - seed_length in
      let n =
        Int.of_float ((Float.sqrt ((8. *. Float.of_int x) +. 1.) -. 1.) /. 2.) + 1
      in
      let offset = x - (n * (n - 1) / 2) in
      inverse_triangular ((2 * n) - 2 - offset))
  in
  let char_at pos = seed.(inverse_triangular pos) in
  char_at

let part1 () =
  let start = pw_start - 1 in
  String.init pw_length ~f:(fun offset -> char_at (start + offset))

let part2 () =
  let start = pw_start + 100_000_000_000_000 - 1 in
  String.init pw_length ~f:(fun offset -> char_at (start + offset))

let () =
  Prelude.Runner.run_any Fn.id Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
