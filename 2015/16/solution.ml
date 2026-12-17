open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Parser = struct
  open Angstrom

  let int = take_while1 Char.is_digit >>| Int.of_string

  let item =
    let* name = take_while1 (Fn.non @@ Char.equal ':') <* string ": " in
    let+ count = int <* option "" (string ", ") in
    (name, count)

  let parser =
    let* name = take_while1 (Fn.non @@ Char.equal ':') <* string ": " in
    let* items = many1 item in
    return (name, items |> Map.of_alist_exn (module String))

  let parse s = Angstrom.parse_string ~consume:All parser s |> Result.ok_or_failwith
end

let expected =
  Map.of_alist_exn
    (module String)
    [ ("children", 3)
    ; ("cats", 7)
    ; ("samoyeds", 2)
    ; ("pomeranians", 3)
    ; ("akitas", 0)
    ; ("vizslas", 0)
    ; ("goldfish", 5)
    ; ("trees", 3)
    ; ("cars", 2)
    ; ("perfumes", 1)
    ]

let sues = List.map lines ~f:Parser.parse

let part1 () =
  let best_match =
    List.foldi sues ~init:(-1, 0) ~f:(fun i ((_, count) as acc) (_, items) ->
      let matched =
        Map.counti items ~f:(fun ~key:n ~data:c ->
          match Map.find expected n with
          | None -> false
          | Some c' -> c = c')
      in
      if matched > count then (i + 1, matched) else acc)
  in
  fst best_match

let part2 () =
  let best_match =
    List.foldi sues ~init:(-1, 0) ~f:(fun i ((_, count) as acc) (_, items) ->
      let matched =
        Map.counti items ~f:(fun ~key:n ~data:c ->
          match (n, Map.find expected n) with
          | _, None -> false
          | ("cats" | "trees"), Some c' -> c > c'
          | ("pomeranians" | "goldfish"), Some c' -> c < c'
          | _, Some c' -> c = c')
      in
      if matched > count then (i + 1, matched) else acc)
  in
  fst best_match

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
