open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin
let keypad = [| [| 1; 2; 3 |]; [| 4; 5; 6 |]; [| 7; 8; 9 |] |]

let move (x, y) = function
  | 'U' -> (x, max 0 (y - 1))
  | 'D' -> (x, min 2 (y + 1))
  | 'L' -> (max 0 (x - 1), y)
  | 'R' -> (min 2 (x + 1), y)
  | _ -> invalid_arg "Invalid keypress"

let part1 () =
  List.fold
    lines
    ~init:((1, 1), "")
    ~f:(fun (pos, code) line ->
      let ((x, y) as pos) = String.fold ~init:pos ~f:move line in
      let button = keypad.(y).(x) in
      let code = code ^ Int.to_string button in
      (pos, code))
  |> snd

let keypad =
  [| "  1  "; " 234 "; "56789"; " ABC "; "  D  " |] |> Array.map ~f:String.to_array

let move (x, y) m =
  let nx, ny =
    match m with
    | 'U' -> (x, y - 1)
    | 'D' -> (x, y + 1)
    | 'L' -> (x - 1, y)
    | 'R' -> (x + 1, y)
    | _ -> invalid_arg "Invalid keypress"
  in
  if 0 <= nx && nx < 5 && 0 <= ny && ny < 5 && Char.(keypad.(ny).(nx) <> ' ')
  then (nx, ny)
  else (x, y)

let part2 () =
  List.fold
    lines
    ~init:((1, 1), "")
    ~f:(fun (pos, code) line ->
      let ((x, y) as pos) = String.fold ~init:pos ~f:move line in
      let button = keypad.(y).(x) in
      let code = code ^ String.make 1 button in
      (pos, code))
  |> snd

let () =
  Prelude.Runner.run ~fmt:Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
