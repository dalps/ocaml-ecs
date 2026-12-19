(* Components are implemented as type identifiers. Reference: the [Type] module of the standard library. *)

open Utils

type (_, _) eq = Equal : ('a, 'a) eq
type _ cid = ..

(** A component is a module that extends the [query] extensible variant type. *)
module type COMPONENT = sig
  type t
  type _ cid += Id : t cid
end

module Component = struct
  type !'a t = (module COMPONENT with type t = 'a)

  let unify (type c d) ((module C) : c t) ((module D) : d t) : (c, d) eq option
      =
    match C.Id with D.Id -> Some Equal | _ -> None
end

module Key = struct
  type t = V : 'a Component.t -> t

  (* let equal (V (module C)) (V (module D)) = C.Id = D.Id *)
  (* let equal = ( = ) *)
  let equal (V c) (V d) = Component.unify c d |> O.is_some
  let hash = Hashtbl.hash
end

module Table = struct
  module T = Hashtbl.Make (Key)

  type binding = B : 'a Component.t * 'a -> binding
  type t = binding T.t

  let find : type a. a Component.t -> t -> a option =
   fun q h ->
    match T.find h (V q) with
    | exception Not_found -> None
    | B (q', v) -> (
        match Component.unify q q' with Some Equal -> Some v | None -> None)

  let add (type a) (k : a Component.t) (v : a) (h : t) =
    T.add h (V k) (B (k, v))

  let remove (type a) (k : a Component.t) (h : t) = T.remove h (V k)
  let size (h : t) = T.length h
end

type _ query =
  | Seq : 'a query * 'b query -> ('a * 'b) query
  | Alt : 'a query * 'b query -> ('a, 'b) Either.t query
  | Cid : 'a Component.t -> 'a query

(* todo: come up with a way to translate a [cid] constructor to the respective [Component.t] module, so to avoid the (module ..) syntax and use more elegant constructor names in queries. e.g.:

Now:

Cid (module Position) & Cid (module Health)

Ideal:

Position & Health
*)

let ( & ) q1 q2 = Seq (q1, q2)
let ( / ) q1 q2 = Alt (q1, q2)

let rec pp : type a. Format.formatter -> a query -> unit =
 fun out -> function
  | Seq (q, p) -> pf out "%a & %a" pp q pp p
  | Alt (q, p) -> pf out "%a / %a" pp q pp p
  | _ -> pf out "."
