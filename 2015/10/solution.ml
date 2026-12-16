open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let digit_to_char x = Char.of_int (x + Char.to_int '0')
let char_to_digit x = Char.to_int x - Char.to_int '0'

let init =
  In_channel.input_all stdin
  |> String.to_list
  |> List.map ~f:(fun c -> Char.to_int c - Char.to_int '0')

let rec encode acc xs =
  match (xs, acc) with
  | [], acc -> List.rev acc
  | a :: rest, (b, c) :: accrest when a = b -> encode ((b, c + 1) :: accrest) rest
  | a :: rest, acc -> encode ((a, 1) :: acc) rest

let expand xs = List.concat_map xs ~f:(fun (c, count) -> [ count; c ])

let rec apply acc i =
  if i = 0
  then acc
  else (
    let next = expand @@ encode [] acc in
    apply next (i - 1))

let part1 () = apply init 40 |> List.length
let part2 () = apply init 50 |> List.length

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
