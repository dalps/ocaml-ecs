open Utils
open Component

type t = { eid : int; components : Table.t }

let create eid : t = { eid; components = Table.create () }
let get (type a) (q : a Query.t) (e : t) = Query.run q e.components

(** Note: it would be nice to avoid the [(module X)] syntax for the [add] and
    [remove] operations by using a [cid] argument in their signature. This would
    allow us to write for example [Entity.add Health 5 e] instead of
    [Entity.add (module Health) 5 e], where the [Health] tag is bound to
    [Health.Id] like this: [type _ cid += Health = Health.Id].

    However, it is necessary that we refer to the component we'd like to add of
    remove by its module [C] due to how we implement constructor queries in
    [Table.find_constr]. In particular, the conversion of a [a cid] to a
    [a Component.t] creates a new module with a fresh [Id] constructor which
    would fail to match against an instance of a constructor bound to [C.Id] in
    the match performed in [Component.unify_cid]. *)

let add (type a) (q : a component) (v : a) (e : t) : unit =
  Table.add q v e.components

let remove (type a) (q : a component) (e : t) : unit =
  Table.remove q e.components

let size e = Table.size e.components
let compare e1 e2 = compare e1.eid e2.eid
