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

let infer_connections (up, down, left, right) =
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

let infer grid pos = infer_connections (neighbors grid pos)

let calc_score grid =
  Array.foldi grid ~init:0 ~f:(fun y acc cs ->
    acc
    + Array.foldi cs ~init:0 ~f:(fun x acc c ->
      let pos_factor = 1 + y + (1000 * x) in
      acc + (pos_factor * cost c)))

let is_same_grid = [%equal: char array array]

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
  if is_same_grid grid next then next else fill next

module DSU = Prelude.Dsu

let for_each grid f =
  for y = 0 to Array.length grid - 1 do
    for x = 0 to Array.length grid.(0) - 1 do
      f (x, y)
    done
  done

let fill_dsu grid =
  let width = Array.length grid.(0) in
  let vertex_id (x, y) = (y * width) + x in
  let dsu = DSU.create (width * Array.length grid) in
  let total_vertices =
    Array.sum (module Int) grid ~f:(Array.count ~f:(Fn.non @@ Char.equal '#'))
  in
  let connections = function
    | '|' -> [ (0, -1); (0, 1) ]
    | '-' -> [ (-1, 0); (1, 0) ]
    | 'F' -> [ (0, 1); (1, 0) ]
    | '7' -> [ (0, 1); (-1, 0) ]
    | 'L' -> [ (0, -1); (1, 0) ]
    | 'J' -> [ (0, -1); (-1, 0) ]
    | '.' | '#' -> []
    | c -> failwith @@ "Unknown tile: " ^ String.make 1 c
  in
  let union_tile grid (x, y) =
    let current_id = vertex_id (x, y) in
    List.iter
      (connections (get grid (x, y)))
      ~f:(fun (dx, dy) ->
        let neighbor = (x + dx, y + dy) in
        if not (Char.equal (get grid neighbor) '#')
        then DSU.union dsu current_id (vertex_id neighbor))
  in
  for_each grid (union_tile grid);
  let infer_dsu grid (x, y) =
    let up, down, left, right = neighbors grid (x, y) in
    let block_premature_loop (dx, dy) conn =
      match conn with
      | B | C -> conn
      | E ->
        let current_id = vertex_id (x, y) in
        let neighbor_id = vertex_id (x + dx, y + dy) in
        if
          Int.equal (DSU.find dsu current_id) (DSU.find dsu neighbor_id)
          && DSU.size dsu current_id < total_vertices
        then B
        else E
    in
    infer_connections
      ( block_premature_loop (0, -1) up
      , block_premature_loop (0, 1) down
      , block_premature_loop (-1, 0) left
      , block_premature_loop (1, 0) right )
  in
  let rec aux grid =
    let next = Array.copy_matrix grid in
    for_each next (fun (x, y) ->
      if Char.equal next.(y).(x) '.'
      then (
        match infer_dsu next (x, y) with
        | Some c ->
          next.(y).(x) <- c;
          union_tile next (x, y)
        | None -> ()));
    if is_same_grid grid next then next else aux next
  in
  aux grid

let part1 () = grid |> fill |> calc_score
let part2 () = grid |> fill |> fill_dsu |> calc_score

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
