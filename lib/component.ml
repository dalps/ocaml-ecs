(** Components are implemented as type identifiers following the representation
    of {{:https://github.com/ocaml/ocaml/blob/trunk/stdlib/type.ml} [Type.Id]}
    in the standard library. *)

open Utils

module Constr = struct
  include Obj.Extension_constructor

  let equal c d =
    let c_id = id c in
    let d_id = id d in
    Int.equal c_id d_id

  let pp out t = pf out "%s:%d" (name t) (id t)
end

let log = log ~debug:false

type (_, _) eq = Equal : ('a, 'a) eq
type _ query = ..

(** A component is a module that extends the [query] extensible variant type. *)
module type COMPONENT = sig
  type t
  type _ query += Id : t query

  val uid : Constr.t
end

type !'a component = (module COMPONENT with type t = 'a)
type !'a t = 'a component

let make (type a) () : a t =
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

    let uid = Constr.of_val constr
  end in
  (module C : COMPONENT with type t = a)

module Make (Info : sig
  type t
end) : COMPONENT with type t = Info.t =
  (val make () : COMPONENT with type t = Info.t)

let unify (type c d) ((module C) : c t) ((module D) : d t) : (c, d) eq option =
  match C.Id with D.Id -> Some Equal | _ -> None

let unify_cid (type c d) (constr : c query) ((module D) : d t) :
    (c, d) eq option =
  let log s = log ~src:"unify_cid" s in
  match constr with
  | D.Id ->
      log "\x1b[32mOK\x1b[0m";
      Some Equal
  | _ ->
      log "\x1b[31mFAIL\x1b[0m";
      None

module Key = struct
  type t = V : 'a component -> t

  let equal (V (module C)) (V (module D)) =
    let open Constr in
    log "%a vs %a" pp C.uid pp D.uid;
    equal C.uid D.uid

  (* let hash = Hashtbl.hash *)
  let hash (V (module C)) = CCHash.int (Constr.id C.uid)
end

module Table = struct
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
    log "looking for %s" (Constr.of_val c |> Constr.name);
    let k = of_cid c in
    match T.find h (V k) with
    | exception Not_found ->
        log "failed";
        None
    | B (q', v) -> (
        log "found %s, unifying..." (Constr.of_val c |> Constr.name);
        match unify_cid c q' with Some Equal -> Some v | None -> None)

  let add (type a) (k : a component) (v : a) (h : t) = T.add h (V k) (B (k, v))
  let remove (type a) (k : a component) (h : t) = T.remove h (V k)
  let size (h : t) = T.length h
end

type _ query +=
  | Seq : 'a query * 'b query -> ('a * 'b) query
  | Alt : 'a query * 'b query -> ('a, 'b) Either.t query
  | Com : 'a component -> 'a query

module Query = struct
  type 'a t = 'a query

  module Build = struct
    let ( & ) q1 q2 = Seq (q1, q2)
    let ( * ) q1 q2 = Seq (q1, q2)
    let ( / ) q1 q2 = Alt (q1, q2)
    let ( ~! ) c = Com c
  end

  let rec pp : type a. Format.formatter -> a query -> unit =
   fun out -> function
    | Seq (q, p) -> pf out "%a & %a" pp q pp p
    | Alt (q, p) -> pf out "%a / %a" pp q pp p
    | Com c -> pf out "(module _)"
    | c -> pf out "%a" Constr.pp (Constr.of_val c)

  (* type[@component] a = int *)
  (* type%component a = int *)

  (** [run q t] runs the component query [q] of type ['a query] on an
      association table [t] and returns some data of type ['a] if [t] binds the
      combination of components indicated by [q], [None] otherwise. *)
  let rec run : type a. a query -> Table.t -> a option =
   fun q e ->
    let open O in
    match q with
    | Seq (p, r) ->
        begin match run p e with
        | None -> None
        | Some v1 -> (
            match run r e with Some v2 -> Some (v1, v2) | None -> None)
        end
    | Alt (p, r) -> Either.left <$> run p e <+> (Either.right <$> run r e)
    | Com q -> Table.find q e
    | c -> Table.find_constr c e
end
