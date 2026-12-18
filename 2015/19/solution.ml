open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

let [ left; right ] = In_channel.input_all stdin |> Str.split (Str.regexp_string "\n\n")
[@@warning "-8"]

let molecule = right

let subs =
  String.split_lines left
  |> List.map ~f:(fun s ->
    match Str.split (Str.regexp_string " => ") s with
    | [ from; to_ ] -> (String.strip from, String.strip to_)
    | _ -> failwith "Invalid input")
  |> List.to_array

let expand molecule =
  let result = Hash_set.create (module String) in
  Array.iter subs ~f:(fun (from, to_) ->
    for j = 0 to String.length molecule - 1 do
      if String.is_substring_at ~pos:j ~substring:from molecule
      then
        Hash_set.add
          result
          (String.sub molecule ~pos:0 ~len:j
           ^ to_
           ^ String.subo molecule ~pos:(j + String.length from))
    done);
  result

let part1 () = expand molecule |> Hash_set.length

module Grammar = struct
  open Angstrom

  type term =
    | Element of string
    | Call of term * molecule list

  and molecule = term list

  let element =
    let* name =
      consumed (satisfy Char.is_uppercase *> option ' ' (satisfy Char.is_lowercase))
    in
    match name with
    | "Rn" | "Y" | "Ar" -> fail "Expected an element"
    | _ -> return (Element name)

  (* Rn = (, Y = ,, Ar = ). An element can have several argument groups
     when the head of an earlier group is itself expanded. *)
  let molecule =
    fix (fun molecule ->
      let group = string "Rn" *> sep_by1 (string "Y") molecule <* string "Ar" in
      let term =
        let* head = element in
        let* groups = many group in
        return (List.fold groups ~init:head ~f:(fun head args -> Call (head, args)))
      in
      many1 term)

  let parse s = parse_string ~consume:All molecule s |> Result.ok_or_failwith

  let rec term_cost = function
    | Element _ -> 0
    | Call (head, args) ->
      1 + term_cost head + List.sum (module Int) args ~f:molecule_cost

  and molecule_cost terms =
    List.length terms - 1 + List.sum (module Int) terms ~f:term_cost
end

let part2 () =
  let molecule = Grammar.parse (String.strip molecule) in
  Grammar.molecule_cost molecule

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
