open Opam_repo_seeing_eye
open Kwdcmd

let result_conv =
  Arg.Conv.make ~docv:"A file path or URL"
    ~parser:(fun s -> In_channel.with_open_bin s Results.parse |> Result.ok)
    ~pp:Results.pp ()

let diff : (unit, _) result Cmdliner.Cmd.t =
  cmd ~name:"diff" ~doc:"diff two opam repo ci results"
  @@
  let+ older =
    Required.value "OLDER" ~flags:[ "older"; "1" ] ~conv:result_conv ()
  and+ newer =
    Required.value "NEWER" ~flags:[ "newer"; "2" ] ~conv:result_conv ()
  in
  Result.ok
  @@ Fmt.pr "%a" Results.pp
  @@ Results.remove_irrelevant
  @@ Results.diff ~older ~newer

let () =
  Exec.commands ~name:"Opam Repo Seeing Eye"
    ~doc:"An assemblage for overseeing the opam repo CI" [ diff ]
