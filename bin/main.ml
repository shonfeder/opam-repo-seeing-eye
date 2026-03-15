open Opam_repo_seeing_eye
open Bos_setup

let () =
  let older' = Sys.argv.(1) in
  let newer' = Sys.argv.(2) in
  let older = In_channel.with_open_bin older' Results.parse in
  let newer = In_channel.with_open_bin newer' Results.parse in
  Results.diff ~older ~newer |> Fmt.pr "%a" Results.pp
