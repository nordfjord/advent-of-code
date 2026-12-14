open Base
open Stdio

let sw = Prelude.Stopwatch.start ()
let lines = In_channel.input_lines stdin

let is_vowel = function
  | 'a' | 'e' | 'i' | 'o' | 'u' -> 1
  | _ -> 0

let is_forbidden a b =
  Char.(
    (a = 'a' && b = 'b')
    || (a = 'c' && b = 'd')
    || (a = 'p' && b = 'q')
    || (a = 'x' && b = 'y'))

let is_nice s =
  let rec aux vowels double_letters i =
    if i = String.length s - 1
    then (
      let vowels = vowels + is_vowel s.[i] in
      aux vowels double_letters (i + 1))
    else if i >= String.length s
    then vowels >= 3 && double_letters > 0
    else (
      let a, b = (s.[i], s.[i + 1]) in
      if is_forbidden a b
      then false
      else (
        let vowels = vowels + is_vowel a in
        let double_letters = double_letters + if Char.(a = b) then 1 else 0 in
        aux vowels double_letters (i + 1)))
  in
  aux 0 0 0

let part1 () = List.count lines ~f:is_nice

let is_nice s =
  let rec triplets i =
    if i >= String.length s - 2
    then false
    else (
      let a, c = (s.[i], s.[i + 2]) in
      if Char.equal a c then true else triplets (i + 1))
  in
  let rec check_doubles i =
    if i >= String.length s - 1
    then false
    else (
      let str = String.sub s ~pos:i ~len:2 in
      if Option.is_some @@ String.substr_index ~pos:(i + 2) s ~pattern:str
      then true
      else check_doubles (i + 1))
  in
  triplets 0 && check_doubles 0

let part2 () = List.count lines ~f:is_nice

let () =
  Prelude.Runner.run part1 part2;
  printf "Execution time: %.3f ms\n" (sw ())
