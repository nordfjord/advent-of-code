open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let input = In_channel.input_all stdin

let rec find prefix i =
  let inp = input ^ Int.to_string i in
  let x = Stdlib.Digest.MD5.string inp |> Stdlib.Digest.MD5.to_hex in
  if String.is_prefix x ~prefix then i else find prefix (i + 1)

let part1 () = find "00000" 1
let part2 () = find "000000" 1

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
