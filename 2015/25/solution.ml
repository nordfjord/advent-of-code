open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

module Coord = struct
  type t = int * int [@@deriving equal]
end

let next code = code * 252533 % 33554393

let rec step target (r, c) code =
  if Coord.equal (r, c) target
  then code
  else step target (if r = 1 then (c + 1, 1) else (r - 1, c + 1)) (next code)

let part1 () =
  let target = (2978, 3083) in
  step target (1, 1) 20151125

let part2 () = 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
