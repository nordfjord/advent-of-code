open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let parse s =
  match String.split ~on:' ' s with
  (*Vixen can fly 19 km/s for 7 seconds, but then must rest for 124 seconds.*)
  | [ name; _; _; speed; _; _; seconds; _; _; _; _; _; _; sleep; _ ] ->
    (name, Int.of_string speed, Int.of_string seconds, Int.of_string sleep)
  | _ -> failwith "Invalid input"

module Reindeer = struct end

let reindeer = List.map lines ~f:parse

let traveled_after s (_, speed, seconds, sleep) =
  let time = seconds + sleep in
  let cycles = s / time in
  let remainder = s % time in
  (speed * seconds * cycles) + (speed * min seconds remainder)

let part1 () =
  List.fold reindeer ~init:0 ~f:(fun acc r -> max acc (traveled_after 2503 r))

let part2 () =
  let reindeer = Array.of_list reindeer in
  let score = Array.create ~len:(Array.length reindeer) 0 in
  for s = 1 to 2503 do
    let winners =
      Array.foldi reindeer ~init:(0, []) ~f:(fun i (score, winners) r ->
        let distance = traveled_after s r in
        if distance > score
        then (distance, [ i ])
        else if distance = score
        then (score, i :: winners)
        else (score, winners))
    in
    List.iter (snd winners) ~f:(fun winner -> score.(winner) <- score.(winner) + 1)
  done;
  Array.fold score ~init:0 ~f:max

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
