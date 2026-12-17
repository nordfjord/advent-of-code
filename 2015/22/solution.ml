open Base
open Stdio

let sw = Prelude.Stopwatch.start ()

type character =
  { hp : int
  ; dmg : int
  ; mana : int
  ; armor : int
  }

module Spell = struct
  type t =
    | MagicMissile
    | Drain
    | Shield
    | Poison
    | Recharge
  [@@deriving compare, sexp, hash, equal]

  let cost = function
    | MagicMissile -> 53
    | Drain -> 73
    | Shield -> 113
    | Poison -> 173
    | Recharge -> 229

  let duration = function
    | MagicMissile | Drain -> 0
    | Shield | Poison -> 6
    | Recharge -> 5

  let is_effect = function
    | MagicMissile | Drain -> false
    | Shield | Poison | Recharge -> true

  let all = [ MagicMissile; Drain; Shield; Poison; Recharge ]
end

let boss = { hp = 71; dmg = 10; armor = 0; mana = 0 }
let pc = { hp = 50; dmg = 0; mana = 500; armor = 0 }
let plus_hp c hp = { c with hp = c.hp + hp }

let apply_effects effects pc boss =
  let apply_effect (pc, boss) effect =
    match effect with
    | Spell.Shield, 6 -> ({ pc with armor = pc.armor + 7 }, boss, Some (Spell.Shield, 5))
    | Shield, 1 -> ({ pc with armor = pc.armor - 7 }, boss, None)
    | Shield, n -> (pc, boss, Some (Spell.Shield, n - 1))
    | Poison, n ->
      (pc, { boss with hp = boss.hp - 3 }, if n > 1 then Some (Poison, n - 1) else None)
    | Recharge, n ->
      ( { pc with mana = pc.mana + 101 }
      , boss
      , if n > 1 then Some (Recharge, n - 1) else None )
    | _ -> (pc, boss, None)
  in
  let rec loop effects next pc boss =
    match effects with
    | [] -> (pc, boss, next)
    | effect :: rest ->
      (match apply_effect (pc, boss) effect with
       | pc, boss, Some effect -> loop rest (effect :: next) pc boss
       | pc, boss, None -> loop rest next pc boss)
  in
  loop effects [] pc boss

let add_effect action effects =
  if Spell.is_effect action then (action, Spell.duration action) :: effects else effects

let advance_player_turn (pc, boss) action =
  let cost = Spell.cost action in
  let pc = { pc with mana = pc.mana - cost } in
  let pc, boss =
    match action with
    | Drain -> (plus_hp pc 2, plus_hp boss (-2))
    | MagicMissile -> (pc, plus_hp boss (-4))
    | Poison | Shield | Recharge -> (pc, boss)
  in
  (pc, boss)

let advance_boss_turn (pc, boss) =
  let pc = plus_hp pc (-max 1 (boss.dmg - pc.armor)) in
  (pc, boss)

let available_actions pc effects =
  List.filter_map Spell.all ~f:(fun spell ->
    let is_active =
      List.exists effects ~f:(fun (spell', _) -> Spell.equal spell spell')
    in
    let spell_cost = Spell.cost spell in
    if is_active then None else if spell_cost > pc.mana then None else Some spell)

let part1 () =
  let best_cost = ref Int.max_value in
  let rec dfs cost prev_actions (pc, boss, effects) =
    if cost >= !best_cost
    then ()
    else (
      let pc, boss, effects = apply_effects effects pc boss in
      if boss.hp <= 0
      then best_cost := min !best_cost cost
      else
        available_actions pc effects
        |> List.iter ~f:(fun action ->
          let cost = cost + Spell.cost action in
          let pc, boss = advance_player_turn (pc, boss) action in
          let effects = add_effect action effects in
          let actions = action :: prev_actions in
          if boss.hp <= 0
          then best_cost := min !best_cost cost
          else (
            let pc, boss, effects = apply_effects effects pc boss in
            if boss.hp <= 0
            then best_cost := min !best_cost cost
            else (
              let pc, boss = advance_boss_turn (pc, boss) in
              if pc.hp <= 0 then () else dfs cost actions (pc, boss, effects)))))
  in
  dfs 0 [] (pc, boss, []);
  !best_cost

let part2 () =
  let best_cost = ref Int.max_value in
  let rec dfs cost prev_actions (pc, boss, effects) =
    let pc = plus_hp pc (-1) in
    if cost >= !best_cost || pc.hp <= 0
    then ()
    else (
      let pc, boss, effects = apply_effects effects pc boss in
      if boss.hp <= 0
      then best_cost := min !best_cost cost
      else
        available_actions pc effects
        |> List.iter ~f:(fun action ->
          let cost = cost + Spell.cost action in
          let pc, boss = advance_player_turn (pc, boss) action in
          let effects = add_effect action effects in
          let actions = action :: prev_actions in
          if boss.hp <= 0
          then best_cost := min !best_cost cost
          else (
            let pc, boss, effects = apply_effects effects pc boss in
            if boss.hp <= 0
            then best_cost := min !best_cost cost
            else (
              let pc, boss = advance_boss_turn (pc, boss) in
              if pc.hp <= 0 then () else dfs cost actions (pc, boss, effects)))))
  in
  dfs 0 [] (pc, boss, []);
  !best_cost

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
