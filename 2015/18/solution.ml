open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin |> List.map ~f:String.to_array |> Array.of_list

let get grid (x, y) =
  let height = Array.length grid in
  let width = Array.length grid.(0) in
  if 0 <= y && y < height && 0 <= x && x < width then grid.(y).(x) else '.'

let directions =[
  ( -1, -1); (0, -1); (1, -1);
  ( -1,  0);          (1,  0);
  ( -1,  1); (0,  1); (1,  1);
] [@@ocamlformat "disable"]

let neighbors grid (x, y) =
  List.map directions ~f:(fun (dx, dy) -> get grid (x + dx, y + dy))

let evolve grid (x, y) =
  let state = grid.(y).(x) in
  let neighbors = neighbors grid (x, y) in
  let count = List.count neighbors ~f:(Char.equal '#') in
  match (state, count) with
  | '.', 3 -> '#'
  | '#', (2 | 3) -> '#'
  | _ -> '.'

let evolve_grid grid =
  let next = Array.copy_matrix grid in
  for y = 0 to Array.length grid - 1 do
    for x = 0 to Array.length grid.(0) - 1 do
      next.(y).(x) <- evolve grid (x, y)
    done
  done;
  next

let score = Array.sum (module Int) ~f:(Array.count ~f:(Char.equal '#'))

let part1 () =
  let rec aux grid step =
    if step = 100 then score grid else aux (evolve_grid grid) (step + 1)
  in
  aux lines 0

let size = Array.length lines
let corners = [ (0, 0); (0, size - 1); (size - 1, 0); (size - 1, size - 1) ]

let part2 () =
  let grid = Array.copy_matrix lines in
  let rec aux grid step =
    List.iter corners ~f:(fun (x, y) -> grid.(y).(x) <- '#');
    if step = 100 then score grid else aux (evolve_grid grid) (step + 1)
  in
  aux grid 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
