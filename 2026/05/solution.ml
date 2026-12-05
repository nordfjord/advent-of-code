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

  let apply sum i =
    match i with
    | Append x -> (10 * sum) + x
    | Mult x -> x * sum
    | Div x -> sum / x
    | Replace (x, y) ->
      let str = Int.to_string sum in
      Str.global_replace (Str.regexp_string (Int.to_string x)) (Int.to_string y) str
      |> Int.of_string
    | Octal -> Int.of_string (Printf.sprintf "%o" sum)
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
  let seen = Hash_set.create (module Int) in
  let q = Queue.create () in
  let append n =
    Hash_set.add seen n;
    Queue.enqueue q n
  in
  append 0;
  while not (Queue.is_empty q) do
    let sum = Queue.dequeue_exn q in
    List.iter input ~f:(fun i ->
      let next = Instr.apply sum i in
      if (not (Hash_set.mem seen next)) && next <= 9999
      then (
        Queue.enqueue q next;
        Hash_set.add seen next))
  done;
  Hash_set.sum (module Int) seen ~f:Fn.id

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
