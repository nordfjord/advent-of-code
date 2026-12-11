open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Logic = struct
  type t =
    | Add of int
    | Sub of int
  [@@deriving compare, sexp, hash, show, equal]

  type cond =
    | Gt of int
    | Lt of int
    | True
  [@@deriving compare, sexp, hash, show, equal]

  open Angstrom

  let integer =
    let* sign = option '+' (char '-') in
    let* digits = take_while1 Char.is_digit in
    let value = Int.of_string digits in
    return (if Char.equal sign '-' then -value else value)

  let cond =
    let* op = string "if acc " *> (char '>' <|> char '<') in
    let+ n = char ' ' *> integer in
    match op with
    | '>' -> Gt n
    | '<' -> Lt n
    | _ -> True

  let add =
    let* n = string "acc = acc + " *> integer in
    let* conds = many (char ' ') *> option True cond in
    return (Add n, conds)

  let sub =
    let* n = string "acc = " *> integer <* string " - acc" in
    let* conds = many (char ' ') *> option True cond in
    return (Sub n, conds)

  let parser = add <|> sub

  let parse line =
    Angstrom.parse_string ~consume:Consume.Prefix parser line |> Result.ok_or_failwith

  let cond_check cond acc =
    match cond with
    | True -> true
    | Gt n -> acc > n
    | Lt n -> acc < n
end

let logic = List.map lines ~f:Logic.parse

let apply n =
  List.fold logic ~init:n ~f:(fun acc (op, cond) ->
    if Logic.cond_check cond acc
    then (
      match op with
      | Add n -> acc + n
      | Sub n -> n - acc)
    else acc)

let part1 () = apply 2026

let rec collapse ranges =
  match ranges with
  | (alo, ahi) :: (blo, bhi) :: rest ->
    if blo <= ahi + 1
    then collapse ((alo, max ahi bhi) :: rest)
    else (alo, ahi) :: collapse ((blo, bhi) :: rest)
  | x :: rest -> x :: collapse rest
  | [] -> []

let find_ranges ranges =
  List.fold_right logic ~init:ranges ~f:(fun (op, cond) ranges ->
    List.concat_map ranges ~f:(fun (lo, hi) ->
      let new_lo, new_hi =
        match op with
        | Add n -> (lo - n, hi - n)
        | Sub n -> (n - hi, n - lo)
      in
      let new_lo, new_hi =
        match cond with
        | True -> (new_lo, new_hi)
        | Lt n -> (new_lo, min new_hi (n - 1))
        | Gt n -> (max new_lo (n + 1), new_hi)
      in
      [ (if new_lo <= new_hi then Some (new_lo, new_hi) else None)
      ; (match cond with
         | Lt n when hi >= max lo n -> Some (max lo n, hi)
         | Gt n when lo <= min hi n -> Some (lo, min hi n)
         | _ -> None)
      ]
      |> List.filter_opt)
    |> List.sort ~compare:[%compare: int * int]
    |> collapse)

let part2 () =
  find_ranges [ (2026, 2026) ] |> List.sum (module Int) ~f:(fun (lo, hi) -> hi - lo + 1)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
