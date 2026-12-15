open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let solve s =
  let len = String.length s in
  let u = String.length @@ Stdlib.Scanf.unescaped (String.sub s ~pos:1 ~len:(len - 2)) in
  len - u

let part1 () = List.sum (module Int) lines ~f:solve

let solve s =
  let len = String.length s in
  let escaped = String.length @@ String.escaped s in
  2 + escaped - len

let part2 () = List.sum (module Int) lines ~f:solve

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
