open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let parser =
  let open Angstrom in
  let integer = take_while1 Char.is_digit >>| Int.of_string in
  let* a = many (char ' ') *> integer in
  let* b = many (char ' ') *> integer in
  let* c = many (char ' ') *> integer <* many (char ' ') in
  return (a, b, c)

let triangles =
  List.map lines ~f:(fun line ->
    Angstrom.parse_string ~consume:All parser line |> Result.ok_or_failwith)

let is_valid (a, b, c) = a + b > c && a + c > b && b + c > a
let part1 () = List.count triangles ~f:is_valid

let part2 () =
  let triangles =
    List.map triangles ~f:(fun (a, b, c) -> [| a; b; c |]) |> List.to_array
  in
  let height = Array.length triangles - 1 in
  let rec count acc col row =
    if col > 2
    then count acc 0 (row + 3)
    else if row > height
    then acc
    else (
      let a = triangles.(row).(col) in
      let b = triangles.(row + 1).(col) in
      let c = triangles.(row + 2).(col) in
      if is_valid (a, b, c)
      then count (acc + 1) (col + 1) row
      else count acc (col + 1) row)
  in
  count 0 0 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
