open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

module Room = struct
  type t =
    { name : char
    ; recursive : char array array
    ; mundane : char array array
    }
  [@@deriving sexp, equal, compare]

  open Angstrom

  let grid is_cell =
    let row = take_while1 is_cell <* option '\n' (char '\n') in
    let+ rows = many1 row in
    rows |> List.map ~f:String.to_array |> List.to_array

  let is_mundane_cell = function
    | '#' | '.' -> true
    | _ -> false

  let parse =
    let* name = string "Room \"" *> any_char <* string "\":\n\n" in
    let* recursive = grid Char.is_alphanum <* char '\n' in
    let* mundane = grid is_mundane_cell <* option "" (string "\n\n") in
    return { name; recursive; mundane }
end

let lines = In_channel.input_all stdin

let rooms =
  Angstrom.parse_string ~consume:Angstrom.Consume.All (Angstrom.many1 Room.parse) lines
  |> Result.ok_or_failwith
  |> List.map ~f:(fun x -> (x.name, x))
  |> Map.of_alist_exn (module Char)

module RoomDepth = struct
  type t = char * int [@@deriving sexp, equal, compare, hash]
end

module WeightedNode = struct
  type t = int * int [@@deriving compare]
end

module Heap = Prelude.Heap

let north = 0
let east = 1
let south = 2
let west = 3
let directions = [ (-1, 0); (1, 0); (0, -1); (0, 1) ]

let solve expansion_depth =
  let cache = Hashtbl.create (module RoomDepth) in
  let rec summary depth (room : Room.t) =
    Hashtbl.find_or_add cache (room.name, depth) ~default:(fun () ->
      if depth = 0 then mundane_summary room else recursive_summary depth room)
  and mundane_summary room =
    let size = Array.length room.mundane in
    let port = function
      | 0 -> (size / 2, 0)
      | 1 -> (size - 1, size / 2)
      | 2 -> (size / 2, size - 1)
      | 3 -> (0, size / 2)
      | _ -> failwith "invalid side"
    in
    Array.init 4 ~f:(fun source ->
      let sx, sy = port source in
      let distances = Array.make_matrix ~dimx:size ~dimy:size Int.max_value in
      let q = Queue.create () in
      distances.(sy).(sx) <- 0;
      Queue.enqueue q (sx, sy);
      while not (Queue.is_empty q) do
        let x, y = Queue.dequeue_exn q in
        List.iter directions ~f:(fun (dx, dy) ->
          let nx, ny = (x + dx, y + dy) in
          if
            nx >= 0
            && ny >= 0
            && nx < size
            && ny < size
            && Char.equal room.mundane.(ny).(nx) '.'
            && distances.(ny).(nx) = Int.max_value
          then (
            distances.(ny).(nx) <- distances.(y).(x) + 1;
            Queue.enqueue q (nx, ny)))
      done;
      Array.init 4 ~f:(fun target ->
        let tx, ty = port target in
        distances.(ty).(tx)))
  and recursive_summary depth room =
    let size = Array.length room.recursive in
    let child_node_count = size * size * 4 in
    let node_count = child_node_count + 4 in
    let graph = Array.create ~len:node_count [] in
    let child_node x y side = (((y * size) + x) * 4) + side in
    let parent_node side = child_node_count + side in
    let add_edge a b cost =
      if cost <> Int.max_value
      then (
        graph.(a) <- (b, cost) :: graph.(a);
        graph.(b) <- (a, cost) :: graph.(b))
    in
    for y = 0 to size - 1 do
      for x = 0 to size - 1 do
        let child = room.recursive.(y).(x) |> Map.find_exn rooms |> summary (depth - 1) in
        for a = 0 to 3 do
          for b = a + 1 to 3 do
            add_edge (child_node x y a) (child_node x y b) child.(a).(b)
          done
        done;
        if x + 1 < size then add_edge (child_node x y east) (child_node (x + 1) y west) 1;
        if y + 1 < size
        then add_edge (child_node x y south) (child_node x (y + 1) north) 1
      done
    done;
    for i = 0 to size - 1 do
      add_edge (parent_node north) (child_node i 0 north) 0;
      add_edge (parent_node south) (child_node i (size - 1) south) 0;
      add_edge (parent_node west) (child_node 0 i west) 0;
      add_edge (parent_node east) (child_node (size - 1) i east) 0
    done;
    Array.init 4 ~f:(fun source ->
      let distances = Array.create ~len:node_count Int.max_value in
      let heap = Heap.create (module WeightedNode) () in
      distances.(parent_node source) <- 0;
      Heap.add heap (0, parent_node source);
      while not (Heap.is_empty heap) do
        let distance, current = Heap.pop_minimum heap in
        if distance = distances.(current)
        then
          List.iter graph.(current) ~f:(fun (next, cost) ->
            let new_distance = distance + cost in
            if new_distance < distances.(next)
            then (
              distances.(next) <- new_distance;
              Heap.add heap (new_distance, next)))
      done;
      Array.init 4 ~f:(fun target -> distances.(parent_node target)))
  in
  let root = Map.find_exn rooms 'T' |> summary expansion_depth in
  root.(west).(east)

let part1 () = solve 9
let part2 () = 0

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
