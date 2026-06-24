open Opam_repo_seeing_eye
open Kwdcmd

let result_from_file s =
  try In_channel.with_open_bin s Results.parse |> Result.ok
  with Sys_error r -> Error r

let result_from_url s =
  match Ezcurl.get ~tries:3 ~url:s () with
  | Ok resp ->
      Ezcurl_core.string_of_response resp |> Results.of_string |> Result.ok
  | Error (_code, err) -> Error ("curl failed: " ^ err)

let result_conv =
  Arg.Conv.make ~docv:"A file path or URL"
    ~parser:(fun s ->
      match Uri.of_string s |> Uri.scheme with
      | None -> result_from_file s
      | Some ("https" | "http") -> result_from_url s
      | Some scheme -> Error ("unsupported scheme" ^ scheme))
    ~pp:Results.ByError.pp ()

let diff : (unit, _) result Cmdliner.Cmd.t =
  cmd ~name:"diff" ~doc:"diff two opam repo ci results"
  @@
  let+ older =
    Required.value "OLDER" ~flags:[ "older"; "1" ] ~conv:result_conv ()
  and+ newer =
    Required.value "NEWER" ~flags:[ "newer"; "2" ] ~conv:result_conv ()
  in
  Result.ok
  @@ Fmt.pr "%a" Results.ByError.pp
  @@ Results.ByError.remove_irrelevant
  @@ Results.ByError.diff ~older ~newer

let () =
  Format.set_margin 1000;
  Exec.commands ~name:"Opam Repo Seeing Eye"
    ~doc:"An assemblage for overseeing the opam repo CI" [ diff ]
