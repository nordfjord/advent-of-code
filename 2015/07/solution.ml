open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Instr = struct
  type x =
    | Name of string
    | Const of int
  [@@deriving sexp, compare, hash, show]

  type t =
    | Assign of x
    | And of x * x
    | Or of x * x
    | Not of x
    | Rshift of x * int
    | Lshift of x * int
  [@@deriving sexp, compare, hash, show]

  module Parser = struct
    open Angstrom

    let integer = take_while1 Char.is_digit >>| Int.of_string

    let int_or_string =
      choice
        [ (integer >>| fun x -> Const x)
        ; (take_while1 Char.is_alpha >>| fun x -> Name x)
        ]

    let const =
      let* v = int_or_string <* string " -> " in
      let* name = take_while1 Char.is_alpha in
      return (name, Assign v)

    let and_ =
      let* a = int_or_string in
      let* b = string " AND " *> int_or_string in
      let* name = string " -> " *> take_while1 Char.is_alpha in
      return (name, And (a, b))

    let or_ =
      let* a = int_or_string in
      let* b = string " OR " *> int_or_string in
      let* name = string " -> " *> take_while1 Char.is_alpha in
      return (name, Or (a, b))

    let not_ =
      let* a = string "NOT " *> int_or_string in
      let* name = string " -> " *> take_while1 Char.is_alpha in
      return (name, Not a)

    let rshift =
      let* a = int_or_string in
      let* b = string " RSHIFT " *> integer in
      let* name = string " -> " *> take_while1 Char.is_alpha in
      return (name, Rshift (a, b))

    let lshift =
      let* a = int_or_string in
      let* b = string " LSHIFT " *> integer in
      let* name = string " -> " *> take_while1 Char.is_alpha in
      return (name, Lshift (a, b))

    let instr = choice [ const; and_; or_; not_; rshift; lshift ]
    let parse s = parse_string ~consume:Consume.All instr s |> Result.ok_or_failwith
  end

  let parse = Parser.parse
end

let instrs = List.map lines ~f:Instr.parse |> Array.of_list

let solve instrs node =
  let cache = Hashtbl.create (module String) in
  let rec aux node =
    match node with
    | Instr.Const x -> x
    | Name node ->
      Hashtbl.find_or_add cache node ~default:(fun () ->
        let _, instr =
          Array.find_exn instrs ~f:(fun (name, _) -> String.equal name node)
        in
        match instr with
        | Instr.Assign x -> aux x land 0xffff
        | Instr.And (a, b) -> aux a land aux b land 0xffff
        | Instr.Or (a, b) -> aux a lor aux b land 0xffff
        | Instr.Not a -> lnot (aux a) land 0xffff
        | Instr.Rshift (a, b) -> (aux a lsr b) land 0xffff
        | Instr.Lshift (a, b) -> (aux a lsl b) land 0xffff)
  in
  aux node

let part1 () = solve instrs (Name "a")

let part2 () =
  let a = solve instrs (Name "a") in
  let instrs =
    Array.map instrs ~f:(fun (name, instr) ->
      if String.(name = "b") then ("b", Instr.(Assign (Const a))) else (name, instr))
  in
  solve instrs (Name "a")

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
