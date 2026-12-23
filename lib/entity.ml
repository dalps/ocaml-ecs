open Utils
open Component

type t = { eid : int; name : string option; components : Table.t }

let create ?name eid : t = { eid; name; components = Table.create () }
let get q e = Query.run q e.components

(** Note: it would be nice to avoid the [(module X)] syntax for the [add] and
    [remove] operations by referring to through a simpler tag [X]. We could
    write for example [Entity.add Health 5 e] instead of
    [Entity.add (module Health) 5 e].

    However, it is necessary that we refer to the component we'd like to add of
    remove by its module [C] due to how we implement constructor queries in
    [Table.find_constr]. In particular, the conversion of a [a cid] to a
    [a Component.t] creates a new module with a fresh [Id] constructor which
    would fail to match against an instance of a constructor bound to [C.Id] in
    the match performed in [Component.unify_cid]. *)

let add c v e = Table.add c v e.components
let remove c e = Table.remove c e.components
let size e = Table.size e.components
let compare e1 e2 = compare e1.eid e2.eid

let pp out e =
  pf out "%a%d" Format.(pp_print_option pp_print_string) e.name e.eid
