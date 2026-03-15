include Stdlib.Map

module Make (C : OrderedType) = struct
  include Make (C)

  (** [M.relative_complement ~diff a ~not_in:b] is the map with all entries from
      [a] that are not in [b]. Determination of whether the values in the map
      differ is determined by [diff] thus: for [k] such that [mem k a && mem k
      b] if [v = find k a && v' = find k b] then if [diff v' v = None] the
      values are determined to be the same, and if [diff v v' = Some v''], then
      [v''] is the difference of the values. *)

  let relative_complement ~diff (a : 'a t) ~(not_in : 'a t) : 'a t =
    fold
      (fun k v diffs ->
        not_in |> find_opt k
        |> function
        | None ->
            add k v diffs
        | Some v' -> (
          match diff v' v with None -> diffs | Some d -> add k d diffs ) )
      a empty
end
