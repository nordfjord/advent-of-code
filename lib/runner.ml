open Base
open Stdio
module T = Domainslib.Task
module Obj = Stdlib.Obj

let print p x t = printf "Part %d: %s (%.3f ms)\n" p x t

let run
      ?(fmt : ('a -> string) option)
      ?(fmt2 : ('b -> string) option)
      (p1 : unit -> 'a)
      (p2 : unit -> 'b)
  =
  let fmt = Option.value ~default:(Obj.magic Int.to_string) fmt in
  let fmt2 = Option.value ~default:(Obj.magic fmt) fmt2 in
  let p1, p1t = Stopwatch.run p1 in
  let p2, p2t = Stopwatch.run p2 in
  print 1 (fmt p1) p1t;
  print 2 (fmt2 p2) p2t
