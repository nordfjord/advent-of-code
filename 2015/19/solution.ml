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

let reduce molecule =
  let rules = Array.map subs ~f:(fun (lhs, rhs) -> (String.rev rhs, String.rev lhs)) in
  let rec loop count s =
    let best =
      Array.fold rules ~init:None ~f:(fun best (pattern, replacement) ->
        match (String.substr_index s ~pattern, best) with
        | None, _ -> best
        | Some i, Some (j, _, _) when i >= j -> best
        | Some i, _ -> Some (i, pattern, replacement))
    in
    match best with
    | None -> (count, String.rev s)
    | Some (i, pattern, replacement) ->
      loop (count + 1) (String.substr_replace_first s ~pos:i ~pattern ~with_:replacement)
  in
  loop 0 (String.rev molecule)

let part2 () =
  let count, result = reduce molecule in
  printf "%s\n" result;
  count

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
