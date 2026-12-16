open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let doc = Yojson.Safe.from_channel stdin

let part1 () =
  let rec aux = function
    | `Assoc ls -> List.map ls ~f:snd |> List.sum (module Int) ~f:aux
    | `List ls -> List.sum (module Int) ls ~f:aux
    | `Int i -> i
    | _ -> 0
  in
  aux doc

let part2 () =
  let ignore = List.exists ~f:(fun (_, v) -> Poly.(v = `String "red")) in
  let rec aux = function
    | `Assoc ls when ignore ls -> 0
    | `Assoc ls -> List.map ls ~f:snd |> List.sum (module Int) ~f:aux
    | `List ls -> List.sum (module Int) ls ~f:aux
    | `Int i -> i
    | _ -> 0
  in
  aux doc

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
