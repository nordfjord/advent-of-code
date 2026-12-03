open Base
open Stdio

module IntTpl = struct
  type t = int * int [@@deriving sexp, hash, compare, equal]
end

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin
let trees = Hash_set.create (module IntTpl)

let () =
  List.iteri lines ~f:(fun y s ->
    String.iteri s ~f:(fun x c -> if Char.equal c '#' then Hash_set.add trees (x, y)))

let hash_set_sum = Hash_set.sum (module Int)

let part1 () =
  hash_set_sum trees ~f:(fun (lx, ly) ->
    Hash_set.count trees ~f:(fun (rx, ry) ->
      let bottom_y = ly + (rx - lx) in
      ly = ry
      && lx < rx
      && Hash_set.mem trees (lx, bottom_y)
      && Hash_set.mem trees (rx, bottom_y)))

let part2 () =
  hash_set_sum trees ~f:(fun (x, y) ->
    Hash_set.count trees ~f:(fun (right_x, right_y) ->
      (* Start at the topmost corner, using the left one if the top edge is flat. *)
      let dx = right_x - x in
      let dy = right_y - y in
      dx > 0
      && dy >= 0
      && Hash_set.mem trees (x - dy, y + dx)
      && Hash_set.mem trees (right_x - dy, right_y + dx)))

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
