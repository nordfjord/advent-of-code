open Base
open Stdio

module Instr = struct
  type t =
    | Incr of int
    | Half of int
    | Triple of int
    | Jmp of int
    | JumpIfOne of int * int
    | JumpIfEven of int * int
  [@@deriving sexp, hash, compare, equal]

  open Angstrom

  let int =
    let* sign = option '+' (char '-' <|> char '+') in
    let+ digits = take_while1 Char.is_digit >>| Int.of_string in
    if Char.equal sign '-' then -digits else digits

  let register =
    let+ c = char 'a' <|> char 'b' in
    Char.to_int c - Char.to_int 'a'

  let parser =
    let* inst = take_while1 Char.is_alpha <* char ' ' in
    match inst with
    | "inc" ->
      let* reg = register in
      return (Incr reg)
    | "hlf" ->
      let* reg = register in
      return (Half reg)
    | "tpl" ->
      let* reg = register in
      return (Triple reg)
    | "jmp" ->
      let* n = int in
      return (Jmp n)
    | "jio" ->
      let* reg = register <* string ", " in
      let* n = int in
      return (JumpIfOne (reg, n))
    | "jie" ->
      let* reg = register <* string ", " in
      let* n = int in
      return (JumpIfEven (reg, n))
    | _ -> failwith "Invalid instruction"

  let parse s = parse_string ~consume:All parser s |> Result.ok_or_failwith
end

let sw = Prelude.Stopwatch.start ()
let program = In_channel.input_lines stdin |> List.map ~f:Instr.parse |> List.to_array

let run registers program =
  let rec aux i =
    if i >= Array.length program || i < 0
    then registers.(1)
    else (
      match program.(i) with
      | Instr.Incr reg ->
        registers.(reg) <- registers.(reg) + 1;
        aux (i + 1)
      | Half reg ->
        registers.(reg) <- registers.(reg) / 2;
        aux (i + 1)
      | Triple reg ->
        registers.(reg) <- registers.(reg) * 3;
        aux (i + 1)
      | Jmp n -> aux (i + n)
      | JumpIfOne (reg, n) -> if registers.(reg) = 1 then aux (i + n) else aux (i + 1)
      | JumpIfEven (reg, n) -> if registers.(reg) % 2 = 0 then aux (i + n) else aux (i + 1))
  in
  aux 0

let part1 () =
  let registers = Array.create ~len:2 0 in
  run registers program

let part2 () =
  let registers = Array.create ~len:2 0 in
  registers.(0) <- 1;
  run registers program

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
