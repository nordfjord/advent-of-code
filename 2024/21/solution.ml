open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let codes = In_channel.input_lines stdin

let keypad =
  [| [| '7'; '8'; '9' |];
     [| '4'; '5'; '6' |];
     [| '1'; '2'; '3' |];
     [| ' '; '0'; 'A' |]
  |] [@@ocamlformat "disable"]

let dirpad = [|
  [| ' '; '^'; 'A' |];
  [| '<'; 'v'; '>' |]
|] [@@ocamlformat "disable"]

let dirs = [ '<'; '^'; 'v'; '>' ]

module Coord = struct
  type t = int * int [@@deriving hash, sexp, compare, equal]
end

let apply_dir (x, y) = function
  | '<' -> (x - 1, y)
  | '^' -> (x, y - 1)
  | 'v' -> (x, y + 1)
  | '>' -> (x + 1, y)
  | _ -> failwith "invalid direction"

let find_char pad c =
  let rec aux x y =
    if y >= Array.length pad
    then failwith "char not found"
    else if x >= Array.length pad.(y)
    then aux 0 (y + 1)
    else if Char.equal pad.(y).(x) c
    then (x, y)
    else aux (x + 1) y
  in
  aux 0 0

let shortest_paths pad goal start =
  let q = Queue.create () in
  let distances = Hashtbl.create (module Coord) in
  Queue.enqueue q (start, []);
  Hashtbl.set distances ~key:start ~data:0;
  let result = ref [] in
  let goal_length = ref Int.max_value in
  while not (Queue.is_empty q) do
    let (x, y), path = Queue.dequeue_exn q in
    let length = List.length path in
    if length <= !goal_length
    then
      if Char.equal pad.(y).(x) goal
      then (
        goal_length := length;
        result := String.of_list (List.rev path) :: !result)
      else
        List.iter dirs ~f:(fun dir ->
          let x, y = apply_dir (x, y) dir in
          let new_length = length + 1 in
          if
            0 <= y
            && y < Array.length pad
            && 0 <= x
            && x < Array.length pad.(y)
            && Char.(pad.(y).(x) <> ' ')
          then (
            match Hashtbl.find distances (x, y) with
            | Some best when new_length > best -> ()
            | _ ->
              Hashtbl.set distances ~key:(x, y) ~data:new_length;
              Queue.enqueue q ((x, y), dir :: path)))
  done;
  !result

module CacheKey = struct
  type t = int * string [@@deriving sexp, hash, equal, compare]
end

let find_path_length pads code =
  let cache = Hashtbl.create (module CacheKey) in
  let rec aux pads code =
    match pads with
    | [] -> String.length code
    | pad :: rest ->
      let key = (List.length pads, code) in
      Hashtbl.find_or_add cache key ~default:(fun () ->
        String.fold
          code
          ~init:(find_char pad 'A', 0)
          ~f:(fun (start, total) goal ->
            let best =
              shortest_paths pad goal start
              |> List.map ~f:(fun path -> aux rest (path ^ "A"))
              |> List.fold ~init:Int.max_value ~f:Int.min
            in
            (find_char pad goal, total + best))
        |> snd)
  in
  aux pads code

let score =
  List.fold ~init:0 ~f:(fun acc (code, res) ->
    let i = Int.of_string (String.sub ~pos:0 ~len:3 code) in
    acc + (i * res))

let part1 () =
  List.map codes ~f:(fun code -> (code, find_path_length [ keypad; dirpad; dirpad ] code))
  |> score

let part2 () =
  let pads = keypad :: List.init 25 ~f:(fun _ -> dirpad) in
  List.map codes ~f:(fun code -> (code, find_path_length pads code)) |> score

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
