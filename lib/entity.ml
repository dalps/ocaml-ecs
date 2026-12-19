open Utils
open Query

type t = { eid : int; components : Table.t }

let create eid : t = { eid; components = Table.T.create 99 }

(* Running an ['a query] on an entity [e] gives you some data of type ['a], provided the entity satisfies the query. *)
let rec get_ : type a. a query -> t -> a option =
 fun q e ->
  match q with
  | Seq (p, r) ->
      begin match get_ p e with
      | None -> None
      | Some v1 -> (
          match get_ r e with Some v2 -> Some (v1, v2) | None -> None)
      end
  | Alt (p, r) ->
      begin match get_ p e with
      | Some v -> Some (Either.left v)
      | None -> (
          match get_ r e with Some v -> Some (Either.right v) | None -> None)
      end
  | Cid q -> Table.find_constr q e.components

let get = get_

let add (type a) (q : a cid) (v : a) (e : t) : unit =
  Table.add (Component.of_cid q) v e.components

let remove (type a) (q : a Component.t) (e : t) : unit =
  Table.remove q e.components

let size e = Table.size e.components
let compare e1 e2 = compare e1.eid e2.eid
