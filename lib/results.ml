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
    fun m -> Re.replace_string jobs_re ~by:"-j <jobs>" m
  in
  fun a b ->
    let a_err = Option.map remove_job_arguments a.error in
    let b_err = Option.map remove_job_arguments b.error in
    Option.equal String.equal a_err b_err

module ByEntryKind = struct
  module M = Map.Make (struct
    type t = string list

    let compare = List.compare String.compare
  end)

  include M
  type t = result M.t

  let singleton entry = singleton entry.kind entry.result 
  let add entry t = add entry.kind entry.result t
end

(* Uses our overly map module *)
module StrMap = Map.Make (String)

module ByError : sig
  type t
  val empty : t
  val add : entry -> t -> t
  val pp : t Fmt.t
  val diff : t -> t -> t option
  val remove_irrelevant : t -> t
end = struct
  (* entries grouped by error kind *)
  type t = ByEntryKind.t StrMap.t

  let empty = StrMap.empty

  let add entry t = 
    let err = Option.value ~default:"" entry.result.error in
    t |> StrMap.update err
      (function
        | None -> Some (ByEntryKind.singleton entry)
        | Some entries -> Some (ByEntryKind.add entry entries))

  let pp : t Fmt.t =
    fun fmt (t : t) ->
      t |> StrMap.iter (fun err entry -> 
        Fmt.pf fmt "@[  - *%s*@]:@." err;
        entry |> ByEntryKind.iter (fun kind result ->
          Fmt.pf fmt "@[    - (%s):  %a @]@."
            (String.concat ~sep:"/" kind)
            Fmt.string
            (Soup.to_string result.url)))


  let diff_entry =
    let diff older newer =
      if equal_result older newer then None else Some newer
    in
    fun older newer ->
      let r = ByEntryKind.relative_complement ~diff newer ~not_in:older in
      if ByEntryKind.is_empty r then None else Some r

  let diff older newer =
    if StrMap.equal (ByEntryKind.equal equal_result) older newer then
      None
    else
      Option.some @@ StrMap.relative_complement ~diff:diff_entry newer ~not_in:older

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
    Re.execp ignored_patterns s

  let remove_irrelevant (t : t) : t =
    t |> StrMap.filter (fun err _ -> not (is_irrelevant err))
end

module ByPackage : sig
  type t
  val empty : t
  val add : entry -> t -> t
  val iter : (string -> ByError.t -> unit) -> t -> unit
  val pp : t Fmt.t
  val diff : older:t -> newer:t -> t
  val remove_irrelevant : t -> t
end = struct
  (* grouped by package name *)
  type t = ByError.t StrMap.t

  let empty = StrMap.empty
  let iter = StrMap.iter

  let add (entry : entry) (t : t) : t =
    t |> StrMap.update entry.pkg
      (function
        | None -> Some ByError.empty
        | Some errors -> Some (ByError.add entry errors))

  let pp : t Fmt.t =
    fun fmt (t : t) ->
      t |> StrMap.iter (fun pkg errs ->
        Fmt.pf fmt "@[- **%s**@]:@." pkg;
        ByError.pp fmt errs)

  let diff ~(older : t) ~(newer : t) : t =
    StrMap.relative_complement ~diff:ByError.diff newer ~not_in:older

  let remove_irrelevant (t : t) : t =
    StrMap.map ByError.remove_irrelevant t
end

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

let parse_results n = Soup.descendants n

let is_link (e : Soup.element Soup.node) : bool =
  Soup.name e = "a" && Soup.has_attribute "href" e

let gather_result results (node : Soup.element Soup.node) =
  let rec aux ~path (results : ByPackage.t) (n : Soup.element Soup.node) : ByPackage.t =
    (* prerr_endline (Soup.name n) ; *)
    if is_link n then
      let e = entry path n in
      ByPackage.add e results
    else if Soup.no_children n then (
      Printf.eprintf "%% UNEXPECTED: %s\n" (Soup.to_string n);
      let e = entry path n in
      ByPackage.add e results)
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
  |> Soup.fold gather_result ByPackage.empty

let parse ic = ic |> Soup.read_channel |> of_string
