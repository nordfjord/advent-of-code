open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin |> List.to_array

let seed =
  lines.(0)
  |> String.split ~on:' '
  |> Fn.flip List.nth 1
  |> Option.value_exn
  |> String.to_array

let pw_start =
  lines.(1)
  |> Str.split (Str.regexp ": ")
  |> Fn.flip List.nth 1
  |> Option.value_exn
  |> Int.of_string

let pw_length =
  lines.(2)
  |> Str.split (Str.regexp ": ")
  |> Fn.flip List.nth 1
  |> Option.value_exn
  |> Int.of_string

let char_at =
  let seed_length = Array.length seed in
  let triangular n = n * (n + 1) / 2 in
  let block_for index =
    let rec upper_bound n = if triangular n > index then n else upper_bound (2 * n) in
    let rec search lo hi =
      if lo = hi
      then lo
      else (
        let mid = lo + ((hi - lo) / 2) in
        if triangular mid > index then search lo mid else search (mid + 1) hi)
    in
    search 1 (upper_bound 1)
  in
  let rec char_at pos =
    if pos < seed_length
    then seed.(pos)
    else (
      let index = pos - seed_length in
      let n = block_for index in
      let offset = index - triangular (n - 1) in
      char_at ((2 * n) - 2 - offset))
  in
  char_at

let part1 () =
  let len = pw_start + pw_length in
  let result = Array.create ~len '-' in
  Array.iteri seed ~f:(fun i c -> result.(i) <- c);
  let rec fill n pos =
    if pos >= len
    then ()
    else (
      let substr = Array.sub result ~pos:(n - 1) ~len:n in
      Array.rev_inplace substr;
      Array.iteri substr ~f:(fun i c ->
        if i + pos < Array.length result then result.(i + pos) <- c);
      fill (n + 1) (pos + Array.length substr))
  in
  fill 1 (Array.length seed);
  Array.sub result ~pos:(pw_start - 1) ~len:pw_length |> String.of_array

let part2 () =
  let start = pw_start + 100_000_000_000_000 - 1 in
  String.init pw_length ~f:(fun offset -> char_at (start + offset))

let () =
  Prelude.Runner.run_any Fn.id Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
