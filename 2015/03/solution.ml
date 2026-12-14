open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let input = In_channel.input_all stdin

module Coord = struct
  type t = int * int [@@deriving hash, sexp, compare, equal]

  let add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
  let ( + ) = add

  include Comparator.Make (struct
      type t = int * int [@@deriving compare, sexp]
    end)
end

let rec house_count pos houses i =
  if i = String.length input
  then Set.length houses
  else (
    let next_pos =
      Coord.(
        match input.[i] with
        | '>' -> pos + (1, 0)
        | '<' -> pos + (-1, 0)
        | '^' -> pos + (0, 1)
        | 'v' -> pos + (0, -1)
        | _ -> pos)
    in
    house_count next_pos (Set.add houses next_pos) (i + 1))

let part1 () = house_count (0, 0) (Set.singleton (module Coord) (0, 0)) 0

let rec house_count santa robo houses i =
  if i = String.length input
  then Set.length houses
  else (
    let changed_pos = if i % 2 = 0 then santa else robo in
    let next_pos =
      Coord.(
        match input.[i] with
        | '>' -> changed_pos + (1, 0)
        | '<' -> changed_pos + (-1, 0)
        | '^' -> changed_pos + (0, 1)
        | 'v' -> changed_pos + (0, -1)
        | _ -> changed_pos)
    in
    if i % 2 = 0
    then house_count next_pos robo (Set.add houses next_pos) (i + 1)
    else house_count santa next_pos (Set.add houses next_pos) (i + 1))

let part2 () = house_count (0, 0) (0, 0) (Set.singleton (module Coord) (0, 0)) 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
