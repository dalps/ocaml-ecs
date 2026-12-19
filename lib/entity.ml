open Utils
open Query

type t = { eid : int; components : Table.t }

let create eid : t = { eid; components = Table.T.create 99 }

(* Running an ['a query] on an entity [e] gives you some data of type ['a], provided the entity satisfies the query. *)
let rec run_query : type a. a query -> t -> a option =
 fun q e ->
  match q with
  | Seq (p, r) ->
      begin match run_query p e with
      | None -> None
      | Some v1 -> (
          match run_query r e with Some v2 -> Some (v1, v2) | None -> None)
      end
  | Alt (p, r) ->
      begin match run_query p e with
      | Some v -> Some (Either.left v)
      | None -> (
          match run_query r e with
          | Some v -> Some (Either.right v)
          | None -> None)
      end
  | Com q -> Table.find q e.components
  | Cid c -> Table.find_constr c e.components

let get = run_query

(** Note: it would be nice to avoid the [(module X)] syntax for [add] and
    [remove] operations by using a [cid] argument in their signature, so that we
    could write for example [Entity.add Health 5 e] instead of
    [Entity.add (module Health) 5 e], where the [Health] constructor is a pun
    for [Health.Id] defined as [type _ cid += Health = Health.Id] .

    However, it is necessary that we refer to the component we'd like to add of
    remove by its original module name [C] due to how we implement constructor
    queries in [Table.find_constr]. In particular, the conversion of a [a cid]
    to a [a Component.t] creates a new module with a fresh [Id] constructor
    which would fail to match against an instance of a constructor bound to
    [C.Id] in the match we perform in [Component.unify_cid]. *)

let add (type a) (q : a Component.t) (v : a) (e : t) : unit =
  Table.add q v e.components

let remove (type a) (q : a Component.t) (e : t) : unit =
  Table.remove q e.components

let size e = Table.size e.components
let compare e1 e2 = compare e1.eid e2.eid
