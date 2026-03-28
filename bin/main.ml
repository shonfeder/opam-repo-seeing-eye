open Opam_repo_seeing_eye
open Bos_setup
open Kwdcmd

let () =
  Exec.command ~name:"Opam Repo Seeing Eye"
    ~doc:"An assemblage for overseeing the opam repo CI"
  @@
  let+ older' = Required.value "OLDER" ~flags:["older"; "1"] ~conv:Arg.string ()
  and+ newer' =
    Required.value "NEWER" ~flags:["newer"; "2"] ~conv:Arg.string ()
  in
  let older = In_channel.with_open_bin older' Results.parse in
  let newer = In_channel.with_open_bin newer' Results.parse in
  Results.diff ~older ~newer |> Results.remove_irrelevant
  |> Fmt.pr "%a" Results.pp |> Result.ok
