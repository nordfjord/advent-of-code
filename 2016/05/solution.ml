open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let input = In_channel.input_all stdin

let md5s =
  Sequence.unfold ~init:1 ~f:(fun i ->
    let md5 = Stdlib.Digest.MD5.string (input ^ Int.to_string i) in
    Some (md5, i + 1))
  |> Sequence.filter_map ~f:(fun md5 ->
    let at n =
      let c = Char.to_int md5.[n] in
      (c lsr 4, c land 0x0f)
    in
    let a, b = at 0 in
    let c, d = at 1 in
    let e, _ = at 2 in
    if a = 0 && b = 0 && c = 0 && d = 0 && e = 0
    then Some (Stdlib.Digest.MD5.to_hex md5)
    else None)
  |> Sequence.memoize

let part1 () =
  Sequence.take md5s 8 |> Sequence.map ~f:(fun s -> s.[5]) |> String.of_sequence

let part2 () =
  Sequence.filter md5s ~f:(fun s ->
    Char.is_digit s.[5] && Char.to_int s.[5] < Char.to_int '8')
  |> Sequence.fold_until
       ~init:(Array.create ~len:8 ' ')
       ~f:(fun pw s ->
         let pos = Char.to_int s.[5] - Char.to_int '0' in
         let c = s.[6] in
         if Char.equal pw.(pos) ' ' then pw.(pos) <- c;
         if Array.for_all pw ~f:(Fn.non @@ Char.equal ' ')
         then Continue_or_stop.Stop pw
         else Continue pw)
       ~finish:(fun pw -> pw)
  |> String.of_array

let () =
  Prelude.Runner.run ~fmt:Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
