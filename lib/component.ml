(** Components are implemented as type identifiers following the representation
    of
    {{:https://github.com/ocaml/ocaml/blob/trunk/stdlib/type.ml}[Stdlib.Type.Id]}.
*)

open Utils

(* When used as keys in [Table] below, component values are hashed and matched against each other using the built-in [extension_constructor] type. *)
module Xconstr = struct
  include Obj.Extension_constructor

  let equal c d =
    let c_id = id c in
    let d_id = id d in
    Int.equal c_id d_id

  let hash c = Hashtbl.hash (id c)
  let pp out t = pf out "%s:%d" (name t) (id t)
end

let log = log ~debug:false

type (_, _) eq = Equal : ('a, 'a) eq
type _ query = ..

(** A component is a module that extends the [query] extensible variant type. *)
module type COMPONENT = sig
  type t
  type _ query += Id : t query

  val uid : extension_constructor
end

type !'a component = (module COMPONENT with type t = 'a)
type !'a t = 'a component

let make (type a) () : a component =
  let module C = struct
    type t = a
    type _ query += Id : t query

    let uid = [%extension_constructor Id]
  end in
  (module C : COMPONENT with type t = a)

let of_cid (type a) (constr : a query) =
  let module C = struct
    type t = a
    type _ query += Id : t query

    let uid = Xconstr.of_val constr
  end in
  (module C : COMPONENT with type t = a)

let equal (type c d) (module C : COMPONENT with type t = c)
    (module D : COMPONENT with type t = d) =
  let open Xconstr in
  log "%a vs %a" pp C.uid pp D.uid;
  equal C.uid D.uid

let hash (type c) (module C : COMPONENT with type t = c) = Xconstr.hash C.uid

module type INFO = sig
  type t
end

module Make (Info : INFO) = (val make () : COMPONENT with type t = Info.t)

let unify (type c d) ((module C) : c component) ((module D) : d component) :
    (c, d) eq option =
  match C.Id with D.Id -> Some Equal | _ -> None

let unify_cid (type c d) (constr : c query) ((module D) : d component) :
    (c, d) eq option =
  let log s = log ~src:"unify_cid" s in
  match constr with
  | D.Id ->
      log "\x1b[32mOK\x1b[0m";
      Some Equal
  | _ ->
      log "\x1b[31mFAIL\x1b[0m";
      None

(** Mutable heterogenous value map indexed by components, based on:
    https://github.com/dbuenzli/hmap/blob/master/src/hmap.ml *)
module Table = struct
  module Key = struct
    type t = V : 'a component -> t

    let equal (V c) (V d) = equal c d
    let hash (V c) = hash c
  end

  module T = Hashtbl.Make (Key)

  type binding = B : 'a component * 'a -> binding
  type t = binding T.t

  let create () = T.create 99

  (** Look for the value a component. *)
  let find : type a. a component -> t -> a option =
   fun q h ->
    match T.find h (V q) with
    | exception Not_found -> None
    | B (q', v) -> (
        match unify q q' with Some Equal -> Some v | None -> None)

  (** Like [find] but the component module [C] is referred to by a variant of
      the extensible type [cid] that is bound to [C.Id]. It is powered by
      {{:https://ocaml.org/manual/5.5/extensiblevariants.html#constr-def} this
       OCaml syntax}.

      This method enables the more elegant constructor syntax for queries. *)
  let find_constr : type a. a query -> t -> a option =
   fun c h ->
    let log s = log ~src:"find_constr" s in
    log "looking for %s" (Xconstr.of_val c |> Xconstr.name);
    let k = of_cid c in
    match T.find h (V k) with
    | exception Not_found ->
        log "failed";
        None
    | B (q', v) -> (
        log "found %s, unifying..." (Xconstr.of_val c |> Xconstr.name);
        match unify_cid c q' with Some Equal -> Some v | None -> None)

  (* Using [T.replace] instead [T.add] to preserve uniqueness of bindings. *)
  let add (type a) (k : a component) (v : a) (h : t) =
    T.replace h (V k) (B (k, v))

  let remove (type a) (k : a component) (h : t) = T.remove h (V k)
  let size (h : t) = T.length h
end
