open Opam_repo_seeing_eye
module M = Map.Make (String)

let show m =
  M.to_list m
  |> List.map (fun (k, v) -> Printf.sprintf "%s -> %i" k v)
  |> String.concat ";"

let () =
  let diff a b = if Int.equal a b then None else Some b in
  let a = M.of_list [("a", 1); ("b", 2); ("c", 3)]
  and b = M.of_list [("a", 1); ("b", 0); ("c", 3); ("d", 4)] in
  if not (M.relative_complement ~diff b ~not_in:b |> M.is_empty) then
    failwith "Self-diff not empty" ;
  let expected = M.of_list [("b", 2)]
  and actual = M.relative_complement ~diff a ~not_in:b in
  if not (M.equal Int.equal expected actual) then failwith (show actual) ;
  let expected = M.of_list [("b", 0); ("d", 4)]
  and actual = M.relative_complement ~diff b ~not_in:a in
  if not (M.equal Int.equal expected actual) then failwith (show actual)
