open Base
open Stdio

module Item = struct
  type t =
    { cost : int
    ; damage : int
    ; armor : int
    }
end

module Character = struct
  type t =
    { hp : int
    ; damage : int
    ; armor : int
    }

  let equip pc (item : Item.t) =
    { pc with damage = pc.damage + item.damage; armor = pc.armor + item.armor }
end

let boss = Character.{ hp = 109; damage = 8; armor = 2 }

let weapons =
  [ ("Dagger", Item.{ cost = 8; damage = 4; armor = 0 })
  ; ("Shortsword", { cost = 10; damage = 5; armor = 0 })
  ; ("Warhammer", { cost = 25; damage = 6; armor = 0 })
  ; ("Longsword", { cost = 40; damage = 7; armor = 0 })
  ; ("Greataxe", { cost = 74; damage = 8; armor = 0 })
  ]

let armors =
  [ ("None", Item.{ cost = 0; damage = 0; armor = 0 })
  ; ("Leather", { cost = 13; damage = 0; armor = 1 })
  ; ("Chainmail", { cost = 31; damage = 0; armor = 2 })
  ; ("Splintmail", { cost = 53; damage = 0; armor = 3 })
  ; ("Bandedmail", { cost = 75; damage = 0; armor = 4 })
  ; ("Platemail", { cost = 102; damage = 0; armor = 5 })
  ]

let rings =
  [ ("None1", Item.{ cost = 0; damage = 0; armor = 0 })
  ; ("None2", Item.{ cost = 0; damage = 0; armor = 0 })
  ; ("Damage +1", { cost = 25; damage = 1; armor = 0 })
  ; ("Damage +2", { cost = 50; damage = 2; armor = 0 })
  ; ("Damage +3", { cost = 100; damage = 3; armor = 0 })
  ; ("Defense +1", { cost = 20; damage = 0; armor = 1 })
  ; ("Defense +2", { cost = 40; damage = 0; armor = 2 })
  ; ("Defense +3", { cost = 80; damage = 0; armor = 3 })
  ]

let ring_options =
  List.append (List.map rings ~f:(fun (a, x) -> [ (a, x) ]))
  @@ (List.cartesian_product rings rings
      |> List.filter ~f:(fun ((a, _), (b, _)) -> String.(a <> b))
      |> List.map ~f:(fun (a, b) -> [ a; b ]))

let rec fight (boss : Character.t) (pc : Character.t) =
  let boss = { boss with hp = boss.hp - max 1 (pc.damage - boss.armor) } in
  let pc = { pc with hp = pc.hp - max 1 (boss.damage - pc.armor) } in
  if boss.hp <= 0 then true else if pc.hp <= 0 then false else fight boss pc

let sw = Prelude.Stopwatch.start ()

let combinations =
  List.concat_map weapons ~f:(fun (_, w) ->
    List.concat_map armors ~f:(fun (_, a) ->
      List.map ring_options ~f:(fun rings -> List.append [ w; a ] (List.map rings ~f:snd))))

let pc = Character.{ hp = 100; damage = 0; armor = 0 }

let part1 () =
  List.fold combinations ~init:Int.max_value ~f:(fun acc items ->
    let pc = List.fold items ~init:pc ~f:Character.equip in
    let cost = List.sum (module Int) items ~f:(fun i -> i.cost) in
    if fight boss pc then min acc cost else acc)

let part2 () =
  List.fold combinations ~init:0 ~f:(fun acc items ->
    let pc = List.fold items ~init:pc ~f:Character.equip in
    let cost = List.sum (module Int) items ~f:(fun i -> i.cost) in
    if fight boss pc then acc else max acc cost)

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
