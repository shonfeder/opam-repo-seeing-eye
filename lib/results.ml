open Bos_setup
open Lambdasoup

let squash =
  let ws = Re.Perl.compile_pat "\\s+" in
  fun s -> Re.replace ws ~f:(fun _ -> " ") s |> String.trim

type result = { error : string option; url : string }

module Entry : sig
  type t = private { pkg : string; kind : string list; result : result }
  val v : pkg:string -> kind:string list -> error:string option -> url:string -> t
end = struct
  type t = { pkg : string; kind : string list; result : result }

  let normalize_error_msg =
    let jobs_re = Re.Perl.compile_pat "-j *[0-9]+" in
    fun msg ->
      msg
      |> squash
      |> Astring.String.cut ~sep:" "
      |> function
        | None -> msg
        | Some (_pkg_name, msg') ->
          Re.replace_string jobs_re ~by:"-j <jobs>" msg'

  let v ~pkg ~kind ~error ~url =
    let error = error |> Option.map normalize_error_msg in
    {pkg; kind = pkg :: kind; result = {error; url}}
end

let equal_result a b =
    Option.equal String.equal a.error b.error

module ByEntryKind = struct
  module M = Map.Make (struct
    type t = string list

    let compare = List.compare String.compare
  end)

  include M
  type t = result M.t

  let singleton (entry : Entry.t) = singleton entry.kind entry.result 
  let add (entry : Entry.t) t = add entry.kind entry.result t
end

(* Uses our overly map module *)
module StrMap = Map.Make (String)

module ByError : sig
  type t
  val empty : t
  val add : Entry.t -> t -> t
  val pp : t Fmt.t
  val diff : older:t -> newer:t -> t
  val remove_irrelevant : t -> t
end = struct
  (* entries grouped by error kind *)
  type t = ByEntryKind.t StrMap.t

  let empty = StrMap.empty

  let add (entry : Entry.t) t = 
    let err = Option.value ~default:"" entry.result.error in
    t |> StrMap.update err
      (function
        | None -> Some (ByEntryKind.singleton entry)
        | Some entries -> Some (ByEntryKind.add entry entries))

  let pp : t Fmt.t =
    let total_errors = ref 0 in
    fun fmt (t : t) ->
      Format.pp_set_margin fmt 10000; 
      t |> StrMap.iter (fun err entries -> 
        let n = ByEntryKind.cardinal entries in
        total_errors := !total_errors + n;
        Fmt.pf fmt "@[<hov 3>- **%s** (%d)@]:@." err n;
        Fmt.pf fmt "@[@.  <details> @]@.@.";
        entries |> ByEntryKind.iter (fun kind result ->
          Fmt.pf fmt "@[<hov 4>  - (%s): %s @]@."
            (String.concat ~sep:"/" kind)
            result.url);
        Fmt.pf fmt "@[@.  </details> @]@.@.");
      Fmt.pf fmt "@.@.@[**TOTAL ERRORS**: %d @]" !total_errors



  let diff_entry =
    let diff older newer =
      if equal_result older newer then None else Some newer
    in
    fun older newer ->
      let r = ByEntryKind.relative_complement ~diff newer ~not_in:older in
      if ByEntryKind.is_empty r then None else Some r

  let diff ~older ~newer =
    StrMap.relative_complement ~diff:diff_entry newer ~not_in:older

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
    t |> StrMap.filter_map (fun err entries ->
        if is_irrelevant err then None
        else
          (* XXX For now, we filter out day10 results, since they are still experimental *)
          let without_day10 =
            ByEntryKind.filter (fun kind _ -> not (List.mem "day10" kind)) entries
          in
          if ByEntryKind.is_empty without_day10 then None
          else Some without_day10)
end

(* module ByPackage : sig *)
(*   type t *)
(*   val empty : t *)
(*   val add : Entry.t -> t -> t *)
(*   val iter : (string -> ByError.t -> unit) -> t -> unit *)
(*   val pp : t Fmt.t *)
(*   val diff : older:t -> newer:t -> t *)
(*   val remove_irrelevant : t -> t *)
(* end = struct *)
(*   (\* grouped by package name *\) *)
(*   type t = ByError.t StrMap.t *)

(*   let empty = StrMap.empty *)
(*   let iter = StrMap.iter *)

(*   let add (entry : Entry.t) (t : t) : t = *)
(*     t |> StrMap.update entry.pkg *)
(*       (function *)
(*         | None -> Some ByError.empty *)
(*         | Some errors -> Some (ByError.add entry errors)) *)

(*   let pp : t Fmt.t = *)
(*     fun fmt (t : t) -> *)
(*       t |> StrMap.iter (fun pkg errs -> *)
(*         Fmt.pf fmt "@[- **%s**@]:@." pkg; *)
(*         ByError.pp fmt errs) *)

(*   let diff ~(older : t) ~(newer : t) : t = *)
(*     StrMap.relative_complement ~diff:ByError.diff newer ~not_in:older *)

(*   let remove_irrelevant (t : t) : t = *)
(*     StrMap.map ByError.remove_irrelevant t *)
(* end *)

let entry (path : string list) (e : Soup.element Soup.node) : Entry.t =
  let pkg, kind =
    match path with
    | "revdeps" :: package :: rest ->
      let revdep_name, _ = Soup.R.leaf_text e |> squash |> Astring.String.cut ~sep:" " |> Option.get in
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
  let error = Soup.leaf_text e in
  let url = Soup.to_string e in
  Entry.v ~pkg ~kind ~error ~url

let parse_results n = Soup.descendants n

let is_link (e : Soup.element Soup.node) : bool =
  Soup.name e = "a" && Soup.has_attribute "href" e

let gather_result results (node : Soup.element Soup.node) =
  let rec aux ~path (results : ByError.t) (n : Soup.element Soup.node) : ByError.t =
    (* prerr_endline (Soup.name n) ; *)
    if is_link n then
      let e = entry path n in
      ByError.add e results
    else if Soup.no_children n then (
      Printf.eprintf "%% UNEXPECTED: %s\n" (Soup.to_string n);
      let e = entry path n in
      ByError.add e results)
    else
      let path' =
        match Soup.child n with
        | Some c' when Soup.is_text c' -> squash (Soup.R.leaf_text c') :: path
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
  |> Soup.fold gather_result ByError.empty

let parse ic = ic |> Soup.read_channel |> of_string
