open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let has_period line period =
  let len = String.length line in
  let resolved = Array.create ~len:period '?' in
  let rec aux i =
    if i >= len
    then true
    else (
      let c = line.[i] in
      let r = Int.rem i period in
      if Char.equal c '?'
      then aux (i + 1)
      else if Char.equal resolved.(r) '?' || Char.equal resolved.(r) c
      then (
        resolved.(r) <- c;
        aux (i + 1))
      else false)
  in
  aux 0

let min_period line =
  let len = String.length line in
  let rec find period =
    if period >= len
    then len
    else if has_period line period
    then period
    else find (period + 1)
  in
  find 1

let part1 () = List.sum (module Int) lines ~f:min_period
let part2 () = min_period (String.concat lines)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
