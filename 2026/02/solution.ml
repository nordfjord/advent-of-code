open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let order = "roygbv"
let color_count = String.length order

let input =
  In_channel.input_line_exn stdin
  |> String.to_array
  |> Array.map ~f:(String.index_exn order)

let distance curr next =
  let steps = next - curr in
  if steps <= 0 then steps + color_count else steps

let part1 () =
  let rec aux curr steps i =
    if i >= Array.length input
    then steps
    else (
      let next = input.(i) in
      let steps = steps + distance curr next in
      aux next steps (i + 1))
  in
  aux 0 0 0

let part2 () =
  let counts = Array.create ~len:color_count 0 in
  Array.iter input ~f:(fun color -> counts.(color) <- counts.(color) + 1);
  (* The farthest forward choice is the first available color going backward. *)
  let rec aux current steps next =
    match next with
    | 0 -> steps
    | n when counts.(n) = 0 -> aux current steps (next - 1)
    | next ->
      let cost = distance current next + ((counts.(next) - 1) * color_count) in
      aux next (steps + cost) (next - 1)
  in
  let steps = counts.(0) * color_count in
  aux 0 steps (color_count - 1)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
