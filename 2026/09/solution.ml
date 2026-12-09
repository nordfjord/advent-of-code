open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let grid = In_channel.input_lines stdin |> List.to_array |> Array.map ~f:String.to_array

let cost = function
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | '.' -> 0
  | '#' -> 0
  | c -> failwith @@ "Unknown tile: " ^ String.make 1 c

let get grid (x, y) =
  if 0 <= y && y < Array.length grid && 0 <= x && x < Array.length grid.(0)
  then grid.(y).(x)
  else '#'

type conn =
  | B (* Blocked *)
  | E (* Empty *)
  | C (* Connect *)

let neighbors grid (x, y) =
  let up =
    match get grid (x, y - 1) with
    | 'J' | 'L' | '#' | '-' -> B
    | '7' | 'F' | '|' -> C
    | _ -> E
  in
  let down =
    match get grid (x, y + 1) with
    | '7' | 'F' | '-' | '#' -> B
    | 'J' | 'L' | '|' -> C
    | _ -> E
  in
  let left =
    match get grid (x - 1, y) with
    | 'J' | '7' | '|' | '#' -> B
    | 'F' | 'L' | '-' -> C
    | _ -> E
  in
  let right =
    match get grid (x + 1, y) with
    | 'F' | 'L' | '|' | '#' -> B
    | 'J' | '7' | '-' -> C
    | _ -> E
  in
  (up, down, left, right)

let simple = function
  | C | E -> E
  | B -> B

let infer grid (x, y) =
  let up, down, left, right = neighbors grid (x, y) in
  match (simple up, simple down, simple left, simple right) with
  (* base cases *)
  | E, E, B, B -> Some '|'
  | B, B, E, E -> Some '-'
  | B, E, B, E -> Some 'F'
  | B, E, E, B -> Some '7'
  | E, B, B, E -> Some 'L'
  | E, B, E, B -> Some 'J'
  (* must connect *)
  | _ ->
    (match (up, down, left, right) with
     | C, C, _, _ -> Some '|'
     | _, _, C, C -> Some '-'
     | _, C, _, C -> Some 'F'
     | _, C, C, _ -> Some '7'
     | C, _, _, C -> Some 'L'
     | C, _, C, _ -> Some 'J'
     | _ -> None)

let print_grid grid =
  for y = 0 to Array.length grid - 1 do
    for x = 0 to Array.length grid.(y) - 1 do
      Stdlib.print_char grid.(y).(x)
    done;
    Stdlib.print_char '\n'
  done;
  printf "\n"

let calc_score grid =
  Array.foldi grid ~init:0 ~f:(fun y acc cs ->
    acc
    + Array.foldi cs ~init:0 ~f:(fun x acc c ->
      let pos_factor = 1 + y + (1000 * x) in
      acc + (pos_factor * cost c)))

let rec fill grid =
  let next = Array.copy_matrix grid in
  for y = 0 to Array.length next - 1 do
    for x = 0 to Array.length next.(0) - 1 do
      if Char.equal next.(y).(x) '.'
      then (
        match infer next (x, y) with
        | Some c -> next.(y).(x) <- c
        | None -> ())
    done
  done;
  if Array.equal (Array.equal Char.equal) grid next then next else fill next

let part1 () =
  let filled = fill grid in
  calc_score filled

let part2 () = 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
