open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Parser = struct
  open Angstrom

  let integer = take_while1 Char.is_digit >>| Int.of_string

  let pkg =
    let* a = integer <* char 'x' in
    let* b = integer <* char 'x' in
    let+ c = integer in
    (a, b, c)

  let parse s = parse_string ~consume:Consume.All pkg s |> Result.ok_or_failwith
end

let pkgs = List.map lines ~f:Parser.parse

let wrapping (l, w, h) =
  let a = l * w in
  let b = w * h in
  let c = h * l in
  (2 * (a + b + c)) + min a (min b c)

let ribbon (l, w, h) =
  let min1 = min l (min w h) in
  let min2 = if min1 = l then min w h else if min1 = w then min l h else min l w in
  (2 * (min1 + min2)) + (l * w * h)

let part1 () = List.sum (module Int) pkgs ~f:wrapping
let part2 () = List.sum (module Int) pkgs ~f:ribbon

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
