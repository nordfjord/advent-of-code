open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let goal = In_channel.input_all stdin |> Int.of_string
let limit = 1_000_000

let part1 () =
  let gifts = Array.create ~len:limit 0 in
  let rec visit elf =
    let rec deliver house =
      if house < limit
      then (
        gifts.(house) <- gifts.(house) + (10 * elf);
        deliver (house + elf))
    in
    deliver elf;
    if gifts.(elf) >= goal then elf else visit (elf + 1)
  in
  visit 1

let part2 () =
  let gifts = Array.create ~len:limit 0 in
  let rec visit elf =
    let rec deliver house visit =
      if house < limit && visit < 50
      then (
        gifts.(house) <- gifts.(house) + (11 * elf);
        deliver (house + elf) (visit + 1))
    in
    deliver elf 0;
    if gifts.(elf) >= goal then elf else visit (elf + 1)
  in
  visit 1

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
