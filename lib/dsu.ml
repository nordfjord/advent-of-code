open Base

type t =
  { parents : int array
  ; size : int array
  }

let create n = { parents = Array.init n ~f:Fn.id; size = Array.create ~len:n 1 }

let find ds element =
  let rec aux current =
    let root = ds.parents.(current) in
    if root <> current
    then (
      let root = aux root in
      ds.parents.(current) <- root;
      root)
    else current
  in
  aux element

let size ds element = ds.size.(find ds element)
let roots ds = Array.filteri ds.parents ~f:( = )

let union ds elem1 elem2 =
  let irep = find ds elem1 in
  let jrep = find ds elem2 in
  if irep <> jrep
  then (
    let isize = ds.size.(irep) in
    let jsize = ds.size.(jrep) in
    if isize < jsize
    then (
      ds.parents.(irep) <- jrep;
      ds.size.(jrep) <- isize + jsize)
    else (
      ds.parents.(jrep) <- irep;
      ds.size.(irep) <- isize + jsize))
