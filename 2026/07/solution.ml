open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Instr = struct
  type t =
    | At of (int * int)
    | Delta of string * (int * int)
    | Between of string * string
  [@@deriving hash, equal, compare, sexp]

  open Angstrom

  let int =
    let* plus_or_minus = option '+' (char '+' <|> char '-') in
    let* digits = take_while1 Char.is_digit >>| Int.of_string in
    return (if Char.equal plus_or_minus '-' then -digits else digits)

  let parser =
    let* name = take_while1 Char.is_alpha in
    let* conj = string " is between " <|> string " is at " <|> string " is " in
    if String.equal conj " is "
    then
      let* x = int <* char ',' in
      let* y = int <* string " from " in
      let* to_ = take_while1 Char.is_alpha in
      return (name, Delta (to_, (x, y)))
    else if String.equal conj " is between "
    then
      let* left = take_while1 Char.is_alpha <* string " and " in
      let* right = take_while1 Char.is_alpha in
      return (name, Between (left, right))
    else
      let* x = int <* char ',' in
      let* y = int in
      return (name, At (x, y))

  let parse line =
    match Angstrom.parse_string ~consume:Consume.Prefix parser line with
    | Ok result -> result
    | Error msg -> failwith ("Parse error: " ^ line ^ "\n" ^ msg)
end

module Coord = struct
  type t = int * int [@@deriving sexp, hash, compare, equal]

  let ( + ) (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
  let ( - ) (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)
  let ( / ) (x, y) n = (x / n, y / n)
end

let part1 () =
  let values = lines |> List.map ~f:Instr.parse in
  let map = Hashtbl.of_alist_multi (module String) values in
  let rec solve node =
    let hints = Hashtbl.find_multi map node in
    List.find_map hints ~f:(function
      | At loc -> Some loc
      | Delta (to_, delta) -> Some Coord.(solve to_ + delta)
      | Between (left, right) -> Some Coord.((solve left + solve right) / 2))
    |> Option.value_exn
  in
  solve "SHOVEL"

let part2 () =
  let clues = List.map lines ~f:(fun line ->
    let name, hint = Instr.parse line in
    match hint with
    | Instr.At xy -> [ name, 1. ], xy
    | Delta (other, offset) -> [ name, 1.; other, -1. ], offset
    | Between (left, right) -> [ name, 2.; left, -1.; right, -1. ], (0, 0))
  in
  let columns =
    List.concat_map clues ~f:(fun (terms, _) -> List.map terms ~f:fst)
    |> List.dedup_and_sort ~compare:String.compare
    |> List.mapi ~f:(fun index name -> name, index)
    |> Hashtbl.of_alist_exn (module String)
  in
  let x_col = Hashtbl.length columns in
  let y_col = x_col + 1 in
  let pivots = Array.create ~len:x_col None in
  let nonzero value = Float.(abs value > 1e-9) in
  let eliminate row col pivot =
    let factor = row.(col) in
    if nonzero factor
    then
      for i = 0 to y_col do
        row.(i) <- row.(i) -. (factor *. pivot.(i))
      done
  in
  List.iter clues ~f:(fun (terms, (x, y)) ->
    let row = Array.create ~len:(y_col + 1) 0. in
    List.iter terms ~f:(fun (name, coefficient) ->
      let col = Hashtbl.find_exn columns name in
      row.(col) <- row.(col) +. coefficient);
    row.(x_col) <- Float.of_int x;
    row.(y_col) <- Float.of_int y;
    Array.iteri pivots ~f:(fun col -> Option.iter ~f:(eliminate row col));
    let rec first_column col =
      if col = x_col || nonzero row.(col) then col else first_column (col + 1)
    in
    let col = first_column 0 in
    if col < x_col
    then (
      let divisor = row.(col) in
      Array.map_inplace row ~f:(fun value -> value /. divisor);
      Array.iter pivots ~f:(Option.iter ~f:(fun other -> eliminate other col row));
      pivots.(col) <- Some row));
  let row = Option.value_exn pivots.(Hashtbl.find_exn columns "X") in
  Float.iround_nearest_exn row.(x_col), Float.iround_nearest_exn row.(y_col)

let print_tpl (x, y) = Int.to_string x ^ "," ^ Int.to_string y

let () =
  Prelude.Runner.run_any print_tpl print_tpl part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
