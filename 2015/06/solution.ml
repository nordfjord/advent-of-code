open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Instr = struct
  type t =
    | On of (int * int) * (int * int)
    | Off of (int * int) * (int * int)
    | Toggle of (int * int) * (int * int)

  open Angstrom

  let integer = take_while1 Char.is_digit >>| Int.of_string

  let applyf grid (x1, y1) (x2, y2) f =
    for x = x1 to x2 do
      for y = y1 to y2 do
        grid.(x).(y) <- f grid.(x).(y)
      done
    done

  let apply grid = function
    | On (l, r) -> applyf grid l r (Fn.const 1)
    | Off (l, r) -> applyf grid l r (Fn.const 0)
    | Toggle (l, r) -> applyf grid l r (fun b -> b lxor 1)

  let apply_p2 grid = function
    | On (l, r) -> applyf grid l r (fun x -> x + 1)
    | Off (l, r) -> applyf grid l r (fun x -> max (x - 1) 0)
    | Toggle (l, r) -> applyf grid l r (fun x -> x + 2)

  let coord =
    let* a = integer <* char ',' in
    let+ b = integer in
    (a, b)

  let parser =
    let* op = string "toggle" <|> string "turn on" <|> string "turn off" <* char ' ' in
    let* left = coord <* string " through " in
    let+ right = coord in
    match op with
    | "toggle" -> Toggle (left, right)
    | "turn on" -> On (left, right)
    | "turn off" -> Off (left, right)
    | _ -> failwith "Invalid op"

  let parse s = parse_string ~consume:Consume.All parser s |> Result.ok_or_failwith
end

let instrs = List.map lines ~f:Instr.parse

let part1 () =
  let grid = Array.make_matrix ~dimx:1000 ~dimy:1000 0 in
  List.iter instrs ~f:(Instr.apply grid);
  Array.sum (module Int) grid ~f:(Array.count ~f:(Int.equal 1))

let part2 () =
  let grid = Array.make_matrix ~dimx:1000 ~dimy:1000 0 in
  List.iter instrs ~f:(Instr.apply_p2 grid);
  Array.sum (module Int) grid ~f:(Array.sum (module Int) ~f:Fn.id)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
