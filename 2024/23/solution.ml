open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin
let graph = Hashtbl.create (module String)

let () =
  List.iter lines ~f:(fun s ->
    match String.split s ~on:'-' with
    | [ a; b ] ->
      Hashtbl.add_multi graph ~key:a ~data:b;
      Hashtbl.add_multi graph ~key:b ~data:a
    | _ -> failwith "Invalid line")

module NodeList = struct
  type t = string list [@@deriving sexp, compare, hash, equal]
end

let is_connected a b =
  Hashtbl.find_multi graph a |> Fn.flip List.mem b ~equal:String.equal

let check_for_3 node =
  let connections = Hashtbl.find_multi graph node in
  List.cartesian_product connections connections
  |> List.filter_map ~f:(fun (a, b) ->
    if String.(a <> b) && is_connected a b
    then Some (List.sort ~compare:String.compare [ node; a; b ])
    else None)

let part1 () =
  let seen = Hash_set.create (module NodeList) in
  Hashtbl.iter_keys graph ~f:(fun node ->
    if Char.(node.[0] = 't') then check_for_3 node |> List.iter ~f:(Hash_set.add seen));
  Hash_set.length seen

let neighbors v = Hashtbl.find_multi graph v |> Set.of_list (module String)

let largest_clique p =
  let best = ref (Set.empty (module String)) in
  let rec bron_kerbosh r p x =
    if Set.length r + Set.length p <= Set.length !best
    then ()
    else if Set.is_empty p && Set.is_empty x
    then (if Set.length r > Set.length !best then best := r)
    else
      Set.fold p ~init:(p, x) ~f:(fun (p, x) v ->
        let neighbors_v = neighbors v in
        bron_kerbosh (Set.add r v) (Set.inter p neighbors_v) (Set.inter x neighbors_v);
        (Set.remove p v, Set.add x v))
      |> ignore
  in
  let x = Set.empty (module String) in
  let r = x in
  bron_kerbosh x p r;
  !best

let part2 () =
  let p = Set.of_list (module String) (Hashtbl.keys graph) in
  let clique = largest_clique p in
  Set.to_list clique |> String.concat ~sep:","

let () =
  Prelude.Runner.run ~fmt2:Fn.id part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
