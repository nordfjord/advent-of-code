open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let input = In_channel.input_all stdin

let part1 () =
  let rec aux acc i =
    if i = String.length input
    then acc
    else if Char.equal input.[i] '('
    then aux (acc + 1) (i + 1)
    else aux (acc - 1) (i + 1)
  in
  aux 0 0

let part2 () =
  let rec aux acc i =
    if acc = -1
    then i
    else if i = String.length input
    then acc
    else if Char.equal input.[i] '('
    then aux (acc + 1) (i + 1)
    else aux (acc - 1) (i + 1)
  in
  aux 0 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
