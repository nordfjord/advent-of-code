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

let part1 () =
  let values = lines |> List.map ~f:Instr.parse in
  let map = Hashtbl.of_alist_multi (module String) values in
  let rec solve node =
    let hints = Hashtbl.find_multi map node in
    List.find_map hints ~f:(function
      | At (x, y) -> Some (x, y)
      | Delta (to_, (dx, dy)) ->
        let x, y = solve to_ in
        Some (x + dx, y + dy)
      | Between (left, right) ->
        let x1, y1 = solve left in
        let x2, y2 = solve right in
        Some ((x1 + x2) / 2, (y1 + y2) / 2))
    |> Option.value_exn
  in
  solve "SHOVEL"

let part2 () =
  let rows = Hashtbl.create (module String) in
  let get terms key = Hashtbl.find terms key |> Option.value ~default:0. in
  let nonzero value = Float.(abs value > 1e-9) in
  let eliminate (terms, (x, y)) key (pivot, (px, py)) =
    let factor = get terms key in
    if nonzero factor
    then (
      Hashtbl.iteri pivot ~f:(fun ~key ~data ->
        Hashtbl.set terms ~key ~data:(get terms key -. (factor *. data)));
      terms, (x -. (factor *. px), y -. (factor *. py)))
    else terms, (x, y)
  in
  List.iter lines ~f:(fun line ->
    let name, hint = Instr.parse line in
    let coefficients, (x, y) =
      match hint with
      | Instr.At xy -> [ name, 1. ], xy
      | Delta (other, offset) -> [ name, 1.; other, -1. ], offset
      | Between (left, right) -> [ name, 2.; left, -1.; right, -1. ], (0, 0)
    in
    let terms = Hashtbl.create (module String) in
    List.iter coefficients ~f:(fun (key, coefficient) ->
      Hashtbl.set terms ~key ~data:(get terms key +. coefficient));
    let _, (x, y) =
      Hashtbl.fold rows ~init:(terms, (Float.of_int x, Float.of_int y))
        ~f:(fun ~key ~data row -> eliminate row key data)
    in
    match List.find (Hashtbl.keys terms) ~f:(fun key -> nonzero (get terms key)) with
    | None -> ()
    | Some key ->
      let coefficient = get terms key in
      Hashtbl.map_inplace terms ~f:(fun value -> value /. coefficient);
      let pivot = terms, (x /. coefficient, y /. coefficient) in
      Hashtbl.map_inplace rows ~f:(fun row -> eliminate row key pivot);
      Hashtbl.set rows ~key ~data:pivot);
  let _, (x, y) = Hashtbl.find_exn rows "X" in
  Float.iround_nearest_exn x, Float.iround_nearest_exn y

let print_tpl (x, y) = Int.to_string x ^ "," ^ Int.to_string y

let () =
  Prelude.Runner.run_any print_tpl print_tpl part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
