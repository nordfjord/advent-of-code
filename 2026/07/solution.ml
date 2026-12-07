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
  let open Z3 in
  let ctx = mk_context [] in
  let ( + ) a b = Arithmetic.mk_add ctx [ a; b ] in
  let ( * ) a b = Arithmetic.mk_mul ctx [ a; b ] in
  let ( = ) a b = Boolean.mk_eq ctx a b in
  let of_int = Arithmetic.Real.mk_numeral_i ctx in
  let mk_int name = Arithmetic.Real.mk_const_s ctx name in
  let solver = Solver.mk_solver ctx None in
  let x n = n ^ " _x" in
  let y n = n ^ " _y" in
  let mk_x n = mk_int (x n) in
  let mk_y n = mk_int (y n) in
  let to_exprs name hint =
    match hint with
    | Instr.At (x, y) -> [ mk_x name = of_int x; mk_y name = of_int y ]
    | Delta (other, (dx, dy)) ->
      [ mk_x name = mk_x other + of_int dx; mk_y name = mk_y other + of_int dy ]
    | Between (left, right) ->
      [ of_int 2 * mk_x name = mk_x left + mk_x right
      ; of_int 2 * mk_y name = mk_y left + mk_y right
      ]
  in
  let constraints =
    List.concat_map lines ~f:(fun line ->
      let name, hint = Instr.parse line in
      to_exprs name hint)
  in
  Solver.add solver constraints;
  let _ = Solver.check solver [] in
  let model = Solver.get_model solver |> Option.value_exn in
  let x =
    Model.eval model (mk_x "X") true
    |> Option.value_exn
    |> Arithmetic.Real.get_numerator
    |> Arithmetic.Integer.get_big_int
    |> Z.to_int
  in
  let y =
    Model.eval model (mk_y "X") true
    |> Option.value_exn
    |> Arithmetic.Real.get_numerator
    |> Arithmetic.Integer.get_big_int
    |> Z.to_int
  in
  (x, y)

let print_tpl (x, y) = Int.to_string x ^ "," ^ Int.to_string y

let () =
  Prelude.Runner.run_any print_tpl print_tpl part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
