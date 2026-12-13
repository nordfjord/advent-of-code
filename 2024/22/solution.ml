open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin |> List.map ~f:Int.of_string
let mix a b = b lxor a
let prune a = a % 16777216

let evolve n =
  let next = n * 64 |> mix n |> prune in
  let next = next / 32 |> mix next |> prune in
  let next = next * 2048 |> mix next |> prune in
  next

let rec get_at iterations n =
  if iterations = 0 then n else get_at (iterations - 1) (evolve n)

let get_price n = n % 10

let make_numbers n =
  let numbers = Array.create ~len:2000 0 in
  Sequence.unfold ~init:n ~f:(fun n -> Some (n, evolve n))
  |> Sequence.map ~f:get_price
  |> Fn.flip Sequence.take 2000
  |> Sequence.iteri ~f:(fun i x -> numbers.(i) <- x);
  let changes =
    Array.mapi numbers ~f:(fun i x -> if i = 0 then 0 else x - numbers.(i - 1))
  in
  (numbers, changes)

module Pattern = struct
  type t = int * int * int * int [@@deriving sexp, hash, compare, equal]
end

let find_patterns (numbers, changes) =
  let result = Hashtbl.create (module Pattern) in
  let rec scan_pattern i =
    if i + 3 >= Array.length changes - 1
    then ()
    else (
      let pattern = (changes.(i), changes.(i + 1), changes.(i + 2), changes.(i + 3)) in
      let value = numbers.(i + 3) in
      if not (Hashtbl.mem result pattern) then Hashtbl.set result ~key:pattern ~data:value;
      scan_pattern (i + 1))
  in
  scan_pattern 1;
  result

let part1 () = List.sum (module Int) lines ~f:(get_at 2000)

let part2 () =
  let tables = List.map lines ~f:(fun x -> make_numbers x |> find_patterns) in
  let totals = Hashtbl.create (module Pattern) in
  List.iter
    tables
    ~f:
      (Hashtbl.iteri ~f:(fun ~key:pattern ~data ->
         match Hashtbl.find totals pattern with
         | Some x -> Hashtbl.set totals ~key:pattern ~data:(x + data)
         | None -> Hashtbl.set totals ~key:pattern ~data));
  Hashtbl.fold totals ~init:0 ~f:(fun ~key:_ ~data acc -> Int.max data acc)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
