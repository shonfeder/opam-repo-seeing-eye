open Bos_setup
open Lambdasoup

type result = {error: string option; url: Soup.element Soup.node}

let equal_result a b =
  Option.equal String.equal a.error b.error && Soup.equal a.url b.url

module Entry = Map.Make (struct
  type t = string list

  let compare = List.compare String.compare
end)

module Map = Map.Make (String)

type t = result Entry.t Map.t

let empty = Map.empty

let add_entry (path : string list) (result : Soup.element Soup.node) (t : t) : t
    =
  let pkg, kind =
    match path with
    | "revdeps" :: package :: rest ->
        let kind = "revdeps" :: List.rev rest in
        let p, _ = Astring.String.cut ~sep:"." package |> Option.get in
        (p, kind)
    | path ->
        let p, _ =
          Astring.String.cut ~sep:"." (Soup.R.leaf_text result) |> Option.get
        in
        (p, List.rev path)
  in
  let result = {error= Soup.leaf_text result; url= result} in
  Map.update pkg
    (function
      | None ->
          Some (Entry.singleton kind result)
      | Some entries ->
          Some (Entry.add kind result entries) )
    t

let pp : t Fmt.t =
 fun fmt (t : t) ->
  Map.iter
    (fun pkg entries ->
      Fmt.pf fmt "@[- **%s**@]:@." pkg ;
      entries
      |> Entry.iter (fun kind result ->
          Fmt.pf fmt "@[  - (%s):  %a @]@."
            (String.concat ~sep:"/" kind)
            Fmt.string
            (Soup.to_string result.url) ) )
    t

let diff_entry =
  let diff older newer =
    if equal_result older newer then None else Some newer
  in
  fun older newer ->
    let r = Entry.relative_complement ~diff newer ~not_in:older in
    if Entry.is_empty r then None else Some r

let diff ~(older : t) ~(newer : t) : t =
  Map.relative_complement ~diff:diff_entry newer ~not_in:older

let parse_results n = Soup.descendants n

let is_link (e : Soup.element Soup.node) : bool =
  Soup.name e = "a" && Soup.has_attribute "href" e

let gather_result results (node : Soup.element Soup.node) =
  let rec aux ~path (results : t) (n : Soup.element Soup.node) : t =
    (* prerr_endline (Soup.name n) ; *)
    if is_link n then add_entry path n results
    else if Soup.no_children n then (
      Printf.printf "%% UNEXPECTED: %s\n" (Soup.to_string n) ;
      add_entry path n results )
    else
      let path' =
        match Soup.child n with
        | Some c' when Soup.is_text c' ->
            Soup.R.leaf_text c' :: path
        | _ ->
            path
      in
      n |> Soup.children |> Soup.elements |> Soup.fold (aux ~path:path') results
  in
  aux ~path:[] results node

let parse ic =
  let open Soup.Infix in
  ic |> Soup.read_channel |> Soup.parse $$ "#main > ul > li" |> Soup.elements
  |> Soup.fold gather_result empty
