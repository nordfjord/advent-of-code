open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let init = In_channel.input_all stdin |> String.to_array

let rec length_encode acc xs =
  match (xs, acc) with
  | [], acc -> List.rev acc
  | a :: rest, (b, c) :: accrest when Char.(a = b) ->
    length_encode ((b, c + 1) :: accrest) rest
  | a :: rest, acc -> length_encode ((a, 1) :: acc) rest

let is_valid pw =
  let rec has_increasing_sequence i =
    if i >= Array.length pw - 2
    then false
    else (
      let a = Char.to_int pw.(i) in
      let b = Char.to_int pw.(i + 1) in
      let c = Char.to_int pw.(i + 2) in
      if a + 1 = b && b + 1 = c then true else has_increasing_sequence (i + 1))
  in
  let rec has_invalid_letter () =
    Array.exists pw ~f:(function
      | 'i' | 'o' | 'l' -> true
      | _ -> false)
  in
  let pair_count () =
    length_encode [] (Array.to_list pw)
    |> List.filter ~f:(fun (_, count) -> count = 2)
    |> List.length
  in
  (not (has_invalid_letter ())) && has_increasing_sequence 0 && pair_count () >= 2

let rec increment_password is_valid pw =
  let pw = Array.copy pw in
  let succ c = Char.of_int_exn (Char.to_int c + 1) in
  let rec aux i =
    if i >= 0
    then (
      let c = pw.(i) in
      if Char.equal c 'z'
      then (
        pw.(i) <- 'a';
        aux (i - 1))
      else pw.(i) <- succ c)
  in
  aux (Array.length pw - 1);
  if is_valid pw then String.of_array pw else increment_password is_valid pw

let part1 () = increment_password is_valid init

let part2 () =
  increment_password is_valid init |> String.to_array |> increment_password is_valid

let () =
  Prelude.Runner.run ~fmt:Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
