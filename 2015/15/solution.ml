open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

module Ingredient = struct
  type t =
    { name : string
    ; capacity : int
    ; durability : int
    ; flavor : int
    ; texture : int
    ; calories : int
    }
  [@@deriving sexp, hash, compare, equal]

  let empty =
    { name = ""; capacity = 0; durability = 0; flavor = 0; texture = 0; calories = 0 }

  let ( * ) a b =
    { a with
      capacity = a.capacity * b
    ; durability = a.durability * b
    ; flavor = a.flavor * b
    ; texture = a.texture * b
    ; calories = a.calories * b
    }

  let ( + ) a b =
    { a with
      capacity = a.capacity + b.capacity
    ; durability = a.durability + b.durability
    ; flavor = a.flavor + b.flavor
    ; texture = a.texture + b.texture
    ; calories = a.calories + b.calories
    }
end

let parser_ =
  let open Angstrom in
  let integer =
    let* sign = option '+' (char '-') in
    let+ n = take_while1 Char.is_digit >>| Int.of_string in
    if Char.equal sign '-' then -n else n
  in
  let* name = take_while1 (Fn.non @@ Char.equal ':') <* string ": capacity " in
  let* capacity = integer <* string ", durability " in
  let* durability = integer <* string ", flavor " in
  let* flavor = integer <* string ", texture " in
  let* texture = integer <* string ", calories " in
  let+ calories = integer in
  Ingredient.{ name; capacity; durability; flavor; texture; calories }

let parse s = Angstrom.parse_string ~consume:All parser_ s |> Result.ok_or_failwith
let ingredients = List.map lines ~f:parse |> Array.of_list

let score valid counts =
  let res =
    Array.foldi counts ~init:Ingredient.empty ~f:(fun i acc count ->
      Ingredient.(acc + (ingredients.(i) * count)))
  in
  if valid res then res.capacity * res.durability * res.flavor * res.texture else 0

let find_max score =
  let best = ref 0 in
  let iterations = ref 0 in
  for i = 0 to 100 do
    for j = 0 to 100 - i do
      for k = 0 to 100 - i - j do
        let l = 100 - i - j - k in
        Int.incr iterations;
        let counts = [| i; j; k; l |] in
        let s = score counts in
        if s > !best then best := s
      done
    done
  done;
  !best

let valid res =
  res.Ingredient.capacity >= 0
  && res.durability >= 0
  && res.flavor >= 0
  && res.texture >= 0

let part2_valid res = valid res && res.calories = 500
let part1 () = find_max @@ score valid
let part2 () = find_max @@ score part2_valid

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
