open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let input = In_channel.input_all stdin

module Gate = struct
  type t =
    | And
    | Or
    | Xor
  [@@deriving sexp, compare, hash, equal]

  let eval t left right =
    match t with
    | And -> left land right
    | Or -> left lor right
    | Xor -> left lxor right
end

module Parser = struct
  open Angstrom

  let integer = take_while1 Char.is_digit >>| Int.of_string

  let init =
    let* name = take_while1 Char.is_alphanum <* string ": " in
    let+ digit = integer in
    (name, digit)

  let gate =
    let* left = take_while1 Char.is_alphanum <* char ' ' in
    let* op = string "AND" <|> string "OR" <|> string "XOR" <* char ' ' in
    let* right = take_while1 Char.is_alphanum <* string " -> " in
    let+ out = take_while1 Char.is_alphanum in
    let op =
      match op with
      | "AND" -> Gate.And
      | "OR" -> Gate.Or
      | "XOR" -> Gate.Xor
      | _ -> failwith "Invalid gate"
    in
    (op, left, right, out)

  let parser =
    let* inits = sep_by1 (char '\n') init <* string "\n\n" in
    let+ gates = sep_by1 (char '\n') gate in
    (inits, gates)

  let parse s = parse_string ~consume:Consume.All parser s |> Result.ok_or_failwith
end

let inits, gates = Parser.parse input

let part1 () =
  let gate_by_output =
    List.map gates ~f:(fun (op, left, right, out) -> (out, (op, left, right)))
    |> Hashtbl.of_alist_exn (module String)
  in
  let values = Hashtbl.of_alist_exn (module String) inits in
  let rec eval_wire wire =
    Hashtbl.find_or_add values wire ~default:(fun () ->
      let op, left, right = Hashtbl.find_exn gate_by_output wire in
      Gate.eval op (eval_wire left) (eval_wire right))
  in
  List.map gates ~f:(fun (_, _, _, out) -> out)
  |> List.filter ~f:(fun wire -> String.is_prefix wire ~prefix:"z")
  |> List.sort ~compare:String.compare
  |> List.fold_right ~init:0 ~f:(fun wire acc -> (acc lsl 1) + eval_wire wire)

let part2 () =
  let gates = Array.of_list gates in
  let swapped = Hash_set.create (module String) in
  let output (_, _, _, output) = output in
  let find_gate op a b =
    Array.find gates ~f:(fun (candidate, left, right, _) ->
      Gate.equal op candidate
      && String.((left = a && right = b) || (left = b && right = a)))
  in
  let find_gate_exn op a b =
    match find_gate op a b with
    | Some gate -> gate
    | None -> failwith "No gate"
  in
  let swap_outputs a b =
    if not (String.equal a b)
    then (
      let index_of_output wire =
        Array.findi gates ~f:(fun _ gate -> String.equal (output gate) wire)
        |> Option.value_exn
        |> fst
      in
      let a_index = index_of_output a in
      let b_index = index_of_output b in
      let a_op, a_left, a_right, _ = gates.(a_index) in
      let b_op, b_left, b_right, _ = gates.(b_index) in
      gates.(a_index) <- (a_op, a_left, a_right, b);
      gates.(b_index) <- (b_op, b_left, b_right, a);
      Hash_set.add swapped a;
      Hash_set.add swapped b)
  in
  let bit_count = List.length inits / 2 in
  let rec repair_adder bit carry =
    if bit = bit_count
    then swap_outputs (Option.value_exn carry) (Printf.sprintf "z%02d" bit)
    else (
      let x = Printf.sprintf "x%02d" bit in
      let y = Printf.sprintf "y%02d" bit in
      let z = Printf.sprintf "z%02d" bit in
      let find_inputs () = (find_gate_exn Gate.Xor x y, find_gate_exn Gate.And x y) in
      let next_carry =
        match carry with
        | None ->
          let sum, _ = find_inputs () in
          swap_outputs (output sum) z;
          let _, generate = find_inputs () in
          output generate
        | Some carry ->
          let propagate, generate = find_inputs () in
          let has_full_adder_gates wire =
            Option.is_some (find_gate Gate.Xor wire carry)
            && Option.is_some (find_gate Gate.And wire carry)
          in
          (* The outputs of the input XOR and AND may themselves be swapped. *)
          if
            (not (has_full_adder_gates (output propagate)))
            && has_full_adder_gates (output generate)
          then swap_outputs (output propagate) (output generate);
          let propagate, _ = find_inputs () in
          let sum = find_gate_exn Gate.Xor (output propagate) carry in
          swap_outputs (output sum) z;
          (* Swapping z may have changed one of the other gates' outputs. *)
          let propagate, generate = find_inputs () in
          let carry_gate = find_gate_exn Gate.And (output propagate) carry in
          let next_carry = find_gate_exn Gate.Or (output generate) (output carry_gate) in
          output next_carry
      in
      repair_adder (bit + 1) (Some next_carry))
  in
  repair_adder 0 None;
  Hash_set.to_list swapped |> List.sort ~compare:String.compare |> String.concat ~sep:","

let () =
  Prelude.Runner.run ~fmt2:Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
