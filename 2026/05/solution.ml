open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

module Instr = struct
  type t =
    | Append of int
    | Mult of int
    | Div of int
    | Replace of int * int
    | Octal
    | Bksp
  [@@deriving compare, equal, hash, sexp]

  let parse' s =
    let portion = String.sub s ~pos:1 ~len:(String.length s - 2) in
    match portion with
    | "bksp" -> Bksp
    | "oct" -> Octal
    | s when Char.(s.[0] = '*') -> Mult (Int.of_string @@ String.subo s ~pos:1)
    | s when Char.(s.[0] = '/') -> Div (Int.of_string @@ String.subo s ~pos:1)
    | s when String.is_substring s ~substring:"->" ->
      (match Str.split (Str.regexp_string "->") s with
       | [ left; right ] -> Replace (Int.of_string left, Int.of_string right)
       | _ -> raise_s (String.sexp_of_t "WTF"))
    | s -> Append (Int.of_string s)

  let parse l = String.split l ~on:' ' |> List.map ~f:parse'

  let replace_digit n x y =
    if x = y
    then n
    else if n = 0
    then if x = 0 then y else 0
    else (
      let rec go n place acc =
        if n = 0
        then acc
        else (
          let d = n % 10 in
          let d = if d = x then y else d in
          go (n / 10) (place * 10) (acc + (d * place)))
      in
      go n 1 0)

  let octal n =
    let rec go n place acc =
      if n = 0
      then acc
      else (
        let d = n % 8 in
        go (n / 8) (place * 10) (acc + (d * place)))
    in
    go n 1 0

  let apply sum i =
    match i with
    | Append x -> (10 * sum) + x
    | Mult x -> x * sum
    | Div x -> sum / x
    | Replace (x, y) when x >= 0 && x <= 9 && y >= 0 && y <= 9 -> replace_digit sum x y
    | Replace (x, y) ->
      let str = Int.to_string sum in
      Str.global_replace (Str.regexp_string (Int.to_string x)) (Int.to_string y) str
      |> Int.of_string
    | Octal -> octal sum
    | Bksp -> sum / 10
end

let input = In_channel.input_line_exn stdin |> Instr.parse

let part1 () =
  let seen = Hash_set.create (module Int) in
  let q = Queue.create () in
  Queue.enqueue q (0, 0);
  while not (Queue.is_empty q) do
    let sum, steps = Queue.dequeue_exn q in
    if steps = 3
    then Hash_set.add seen sum
    else List.iter input ~f:(fun i -> Queue.enqueue q (Instr.apply sum i, steps + 1))
  done;
  Hash_set.sum (module Int) seen ~f:Fn.id

let part2 () =
  (* 0..9999 is only 10k states, so a boolean array plus an explicit stack
     beats hashing every value. Each state is pushed at most once. *)
  let limit = 10_000 in
  let seen = Array.create ~len:limit false in
  let stack = Array.create ~len:limit 0 in
  let sp = ref 0 in
  let push n =
    if not seen.(n)
    then (
      seen.(n) <- true;
      stack.(!sp) <- n;
      Int.incr sp)
  in
  let instrs = Array.of_list input in
  push 0;
  while !sp > 0 do
    Int.decr sp;
    let sum = stack.(!sp) in
    Array.iter instrs ~f:(fun i ->
      let next = Instr.apply sum i in
      if next >= 0 && next <= 9999 then push next)
  done;
  let total = ref 0 in
  for i = 0 to limit - 1 do
    if seen.(i) then total := !total + i
  done;
  !total

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
