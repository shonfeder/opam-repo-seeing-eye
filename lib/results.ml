open Bos_setup
open Lambdasoup

type result = { error : string option; url : Soup.element Soup.node }
type entry = { pkg : string; kind : string list; result : result }

let equal_result  =
  (* The number of jobs a package is built with varies depending on the host 
     it happens to run on, but this can sometime show up in CI error result summaries, 
     and it is not a relevant factor in whether or not two error messages are equal
     for our purposes. *)
  let remove_job_arguments =
    let jobs_re = Re.Perl.compile_pat "-j *[0-9]+" in
    fun m -> Re.replace_string jobs_re ~by:"" m
  in
  fun a b ->
    let a_err = Option.map remove_job_arguments a.error in
    let b_err = Option.map remove_job_arguments b.error in
    Option.equal String.equal a_err b_err

module Entry = Map.Make (struct
  type t = string list

  let compare = List.compare String.compare
end)

module PkgResults = Map.Make (String)

type t = result Entry.t PkgResults .t

let empty = PkgResults .empty

let is_irrelevant s =
  let ignored_patterns =
    [
      (* gcc incompatibility issue *)
       Re.str "-Wimplicit-function-declaration"
    ;  Re.str "-Wincompatible-pointer-types"
    ; (* CI workers timeout or failure *)
       Re.str "(failed: Cancelled)"
    ;  Re.str "(failed: Failed: Internal error)"
    ;  Re.str "(failed: Disconnected: Switch turned off)"
      (* CI worker ran out of space *)
    ; Re.str "(failed: I/O error: No space left on device)"
    ; (* Unable to get package source *)
       Re.str "Failed to get sources of"
    ; (* Package source has been changed *)
       Re.str "Bad checksum"
    ; (* C++ standard library import errors: https://github.com/ocaml/opam-repository/pull/29189#issuecomment-3720387400 *)
       Re.Perl.re "(failed: '[a-z]*' is not a member of 'std')"
    ]
    |> Re.alt
    |> Re.compile
  in
  match s with
  | None -> false
  | Some s ->
    Re.execp ignored_patterns s

let entry (path : string list) (e : Soup.element Soup.node) : entry =
  let pkg, kind =
    match path with
    | "revdeps" :: package :: rest ->
        let revdep_name, _ = Soup.R.leaf_text e |> Astring.String.cut ~sep:" " |> Option.get in
        let kind = "revdeps" :: List.rev (revdep_name :: rest) in
        let p, _ = Astring.String.cut ~sep:"." package |> Option.get in
        (p, kind)
    | path ->
        let p =
          let txt = Soup.R.leaf_text e in
          match Astring.String.cut ~sep:"." txt with
          | None ->
              txt
              (* something other than a package name, e.g., the string "test"  *)
          | Some (p', _) -> p'
        in
        (p, List.rev path)
  in
  let () =
    let root = "https://opam.ci.ocaml.org" in
    let url = Soup.attribute "href" e |> Option.value ~default:"" in
    Soup.set_attribute "href" (root ^ url) e
  in
  let result = { error = Soup.leaf_text e; url = e } in
  { pkg; kind; result }

let add_entry (entry : entry) (t : t) : t =
  PkgResults .update entry.pkg
    (function
      | None -> Some (Entry.singleton entry.kind entry.result)
      | Some entries -> Some (Entry.add entry.kind entry.result entries))
    t

let pp : t Fmt.t =
 fun fmt (t : t) ->
   PkgResults .iter
    (fun pkg entries ->
      Fmt.pf fmt "@[- **%s**@]:@." pkg;
      entries
      |> Entry.iter (fun kind result ->
          Fmt.pf fmt "@[  - (%s):  %a @]@."
            (String.concat ~sep:"/" kind)
            Fmt.string
            (Soup.to_string result.url)))
    t

let diff_entry =
  let diff older newer =
    if equal_result older newer then None else Some newer
  in
  fun older newer ->
    let r = Entry.relative_complement ~diff newer ~not_in:older in
    if Entry.is_empty r then None else Some r

let diff ~(older : t) ~(newer : t) : t =
  PkgResults.relative_complement ~diff:diff_entry newer ~not_in:older

let remove_irrelevant t : t =
  PkgResults.filter_map
    (fun pkg entries ->
      let entries =
        Entry.filter (fun _ v -> not (is_irrelevant v.error)) entries
      in
      if Entry.is_empty entries then None else Some entries)
    t

let parse_results n = Soup.descendants n

let is_link (e : Soup.element Soup.node) : bool =
  Soup.name e = "a" && Soup.has_attribute "href" e

let gather_result results (node : Soup.element Soup.node) =
  let rec aux ~path (results : t) (n : Soup.element Soup.node) : t =
    (* prerr_endline (Soup.name n) ; *)
    if is_link n then
      let e = entry path n in
      add_entry e results
    else if Soup.no_children n then (
      Printf.eprintf "%% UNEXPECTED: %s\n" (Soup.to_string n);
      let e = entry path n in
      add_entry e results)
    else
      let path' =
        match Soup.child n with
        | Some c' when Soup.is_text c' -> Soup.R.leaf_text c' :: path
        | _ -> path
      in
      n |> Soup.children |> Soup.elements |> Soup.fold (aux ~path:path') results
  in
  aux ~path:[] results node

let of_string s =
  let open Soup.Infix in
  Soup.parse s
  $$ "#main > ul > li"
  |> Soup.elements
  |> Soup.fold gather_result empty

let parse ic = ic |> Soup.read_channel |> of_string
