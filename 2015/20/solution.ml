open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let goal = In_channel.input_all stdin |> Int.of_string

let f x =
  let rec loop i acc =
    if i > x / i
    then acc
    else if x % i = 0
    then (
      let j = x / i in
      let sum = if i = j then i else i + j in
      loop (i + 1) (acc + sum))
    else loop (i + 1) acc
  in
  loop 1 0 * 10

let part1 () =
  let rec loop i = if f i >= goal then i else loop (i + 1) in
  loop 1

let f counts x =
  let resolve i =
    if counts.(i) = 50
    then 0
    else (
      counts.(i) <- counts.(i) + 1;
      i)
  in
  let rec loop i acc =
    if i > x / i
    then acc
    else if x % i = 0
    then (
      let j = x / i in
      let sum = if i = j then resolve i else resolve i + resolve j in
      loop (i + 1) (acc + sum))
    else loop (i + 1) acc
  in
  11 * loop 1 0

let part2 () =
  let counts = Array.create ~len:1_000_000 0 in
  let rec loop i = if f counts i >= goal then i else loop (i + 1) in
  loop 1

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
