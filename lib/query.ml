(** Components are implemented as type identifiers based on the {{:https://github.com/ocaml/ocaml/blob/trunk/stdlib/type.ml} [Type.Id]} module of the standard library. *)

open Utils
module Constr = Obj.Extension_constructor

let log = log ~debug:false

type (_, _) eq = Equal : ('a, 'a) eq
type _ cid = ..

(** A component is a module that extends the [query] extensible variant type. *)
module type COMPONENT = sig
  type t
  type _ cid += Id : t cid

  val uid : Constr.t
end

module Component = struct
  type !'a t = (module COMPONENT with type t = 'a)

  let make (type a) () : a t =
    let module C = struct
      type t = a
      type _ cid += Id : t cid

      let uid = Constr.of_val Id
    end in
    (module C : COMPONENT with type t = a)

  let of_cid (type a) (constr : a cid) =
    let module C = struct
      type t = a
      type _ cid += Id : t cid (* trap: creating a new id *)

      let uid = Constr.of_val constr
    end in
    (module C : COMPONENT with type t = a)

  module Make (Info : sig
    type t
  end) : COMPONENT with type t = Info.t =
    (val make () : COMPONENT with type t = Info.t)

  let unify (type c d) ((module C) : c t) ((module D) : d t) : (c, d) eq option
      =
    match C.Id with D.Id -> Some Equal | _ -> None

  let unify_cid (type c d) (constr : c cid) ((module D) : d t) :
      (c, d) eq option =
    let log s = log ~src:"unify_cid" s in
    match constr with
    | D.Id ->
        log "\x1b[32mOK\x1b[0m";
        Some Equal
    | _ ->
        log "\x1b[31mFAIL\x1b[0m";
        None
end

module Key = struct
  type t = V : 'a Component.t -> t

  (* let equal (V (module C)) (V (module D)) = C.Id = D.Id *)
  (* let equal = ( = ) *)
  (* let equal (V c) (V d) = Component.unify c d |> O.is_some *)
  let equal (V (module C)) (V (module D)) =
    let open Constr in
    let c_id = id C.uid in
    let c_name = name C.uid in
    let d_id = id D.uid in
    let d_name = name D.uid in
    log "%s:%d vs %s:%d" c_name c_id d_name d_id;
    Int.equal c_id d_id

  (* let hash = Hashtbl.hash *)
  let hash (V (module C)) = CCHash.int (Constr.id C.uid)
end

module Table = struct
  module T = Hashtbl.Make (Key)

  type binding = B : 'a Component.t * 'a -> binding
  type t = binding T.t

  (** Look for the value a component. *)
  let find : type a. a Component.t -> t -> a option =
   fun q h ->
    match T.find h (V q) with
    | exception Not_found -> None
    | B (q', v) -> (
        match Component.unify q q' with Some Equal -> Some v | None -> None)

  (** Like [find] but the component module [C] is referred to by a variant of
      the extensible type [cid] that is bound to [C.Id]. It is powered by
      {{:https://ocaml.org/manual/5.5/extensiblevariants.html#constr-def} this
       OCaml syntax}.

      This method enables the more elegant constructor syntax for queries. *)
  let find_constr : type a. a cid -> t -> a option =
   fun c h ->
    let log s = log ~src:"find_constr" s in
    log "looking for %s" (Constr.of_val c |> Constr.name);
    let k = Component.of_cid c in
    match T.find h (V k) with
    | exception Not_found ->
        log "failed";
        None
    | B (q', v) -> (
        log "found %s, unifying..." (Constr.of_val c |> Constr.name);
        match Component.unify_cid c q' with
        | Some Equal -> Some v
        | None -> None)

  let add (type a) (k : a Component.t) (v : a) (h : t) =
    T.add h (V k) (B (k, v))

  let remove (type a) (k : a Component.t) (h : t) = T.remove h (V k)
  let size (h : t) = T.length h
end

type _ query =
  | Seq : 'a query * 'b query -> ('a * 'b) query
  | Alt : 'a query * 'b query -> ('a, 'b) Either.t query
  | Com : 'a Component.t -> 'a query
  | Cid : 'a cid -> 'a query

let ( & ) q1 q2 = Seq (q1, q2)
let ( / ) q1 q2 = Alt (q1, q2)
let ( * ) c d = Seq (Cid c, Cid d)
let ( + ) c d = Alt (Cid c, Cid d)
let ( ~! ) c = Cid c

let rec pp : type a. Format.formatter -> a query -> unit =
 fun out -> function
  | Seq (q, p) -> pf out "%a & %a" pp q pp p
  | Alt (q, p) -> pf out "%a / %a" pp q pp p
  | _ -> pf out "."
