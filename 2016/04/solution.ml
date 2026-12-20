open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

let parser =
  let open Angstrom in
  let chars = take_while1 Char.is_alpha in
  let integer = take_while1 Char.is_digit >>| Int.of_string in
  let* ch = sep_by1 (char '-') chars in
  let* sector = char '-' *> integer in
  let* checksum = char '[' *> take_while1 Char.is_alpha <* char ']' in
  return (String.concat ch, sector, checksum)

let lines =
  In_channel.input_lines stdin
  |> List.map ~f:(fun line ->
    Angstrom.parse_string ~consume:All parser line |> Result.ok_or_failwith)

(* checksum is the 5 most common letters in the string, in appearance order *)
let checksum s =
  let freqs =
    String.fold
      s
      ~init:(Map.empty (module Char))
      ~f:(fun acc c ->
        Map.update acc c ~f:(function
          | None -> 1
          | Some n -> n + 1))
  in
  Map.to_alist freqs
  |> List.sort ~compare:(fun (_, a) (_, b) -> Int.compare b a)
  |> Fn.flip List.take 5
  |> List.Assoc.inverse
  |> List.Assoc.group ~equal:Int.equal
  |> List.fold ~init:"" ~f:(fun acc (_, l) ->
    acc ^ String.of_list (List.sort l ~compare:Char.compare))

let real_rooms =
  List.filter lines ~f:(fun (s, _, expected) -> String.(checksum s = expected))

let decrypt s sector =
  String.map s ~f:(fun c ->
    let c = Char.to_int c - Char.to_int 'a' in
    let c = (c + sector) % 26 in
    Char.of_int_exn (c + Char.to_int 'a'))

let part1 () = List.sum (module Int) real_rooms ~f:(fun (_, sector, _) -> sector)

let part2 () =
  List.find_map_exn real_rooms ~f:(fun (s, sector, _) ->
    if String.(decrypt s sector = "northpoleobjectstorage") then Some sector else None)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
