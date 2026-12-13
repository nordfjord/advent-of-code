open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin |> List.map ~f:Int.of_string |> List.to_array

let evolve n =
  let n = n lxor (n lsl 6) land 0xFFFFFF in
  let n = n lxor (n lsr 5) land 0xFFFFFF in
  let n = n lxor (n lsl 11) land 0xFFFFFF in
  n

let rec get_at i n = if i = 0 then n else get_at (i - 1) (evolve n)
let part1 () = Array.sum (module Int) lines ~f:(get_at 2000)

let part2 () =
  let totals = Array.create ~len:130321 0 in
  let seen = Array.create ~len:130321 (-1) in
  Array.iteri lines ~f:(fun b x ->
    let rec aux secret prev code i =
      if i > 2000
      then ()
      else (
        let secret = evolve secret in
        let price = secret % 10 in
        (* The range for a pattern value is -9 - 9 (19 values)
           and a pattern has 4 values. This means we can fit the
           pattern into a single int.
           (((p1 + 9) * 19 + (p2 + 9)) * 19 + (p3 + 9)) * 19 + (p4 + 9)
           this in turn gives 130,321 possible values which is the magic number above.
           Here we apply the formula in a rolling fashion
        *)
        let code = ((code * 19) + (price - prev)) % 130321 in
        if i >= 4 && seen.(code) <> b
        then (
          seen.(code) <- b;
          totals.(code) <- totals.(code) + price);
        aux secret price code (i + 1))
    in
    aux x (x % 10) 0 1);
  Array.fold totals ~init:0 ~f:Int.max

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
