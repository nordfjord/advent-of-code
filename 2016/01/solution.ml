open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let instructions = In_channel.input_all stdin

module Coord = struct
  type t = int * int [@@deriving compare, sexp, equal, hash]

  let mult (x, y) a = (x * a, y * a)
  let add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
  let manhattan (y, x) = Int.abs y + Int.abs x
end

let rotate_r = function
  | -1, 0 -> (0, 1)
  | 0, 1 -> (1, 0)
  | 1, 0 -> (0, -1)
  | 0, -1 -> (-1, 0)
  | _ -> failwith "Invalid direction"

let rotate_l = function
  | -1, 0 -> (0, -1)
  | 0, -1 -> (1, 0)
  | 1, 0 -> (0, 1)
  | 0, 1 -> (-1, 0)
  | _ -> failwith "Invalid direction"

let instructions =
  Str.split (Str.regexp_string ", ") (String.strip instructions)
  |> List.map ~f:(fun s -> (s.[0], Int.of_string (String.subo s ~pos:1)))

let rotate c direction =
  match c with
  | 'L' -> rotate_l direction
  | 'R' -> rotate_r direction
  | _ -> failwith "Invalid input"

let part1 () =
  let rec loop pos direction instrs =
    match instrs with
    | [] -> Coord.manhattan pos
    | (c, d) :: instrs ->
      let direction = rotate c direction in
      let next = Coord.mult direction d |> Coord.add pos in
      loop next direction instrs
  in
  loop (0, 0) (-1, 0) instructions

let part2 () =
  let visited = Hash_set.create (module Coord) in
  Hash_set.add visited (0, 0);
  let rec loop pos direction instrs =
    match instrs with
    | [] -> failwith "Invalid input"
    | (c, d) :: instrs ->
      let direction = rotate c direction in
      let rec walk pos i =
        if i = d
        then `Not_visited pos
        else (
          let next = Coord.add pos direction in
          if Hash_set.mem visited next
          then `Visited next
          else (
            Hash_set.add visited next;
            walk next (i + 1)))
      in
      (match walk pos 0 with
       | `Not_visited pos -> loop pos direction instrs
       | `Visited n -> Coord.manhattan n)
  in
  loop (0, 0) (-1, 0) instructions

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
