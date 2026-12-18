open Utils
open Query

module Table = Hmap.Make (struct
  type 'a t = 'a query
end)

module T = Table

let k = Table.Key.create

type t = { id : int; mutable components : Table.t }

let create id : t = { id; components = T.empty }

(* Running an ['a query] on an entity [e] gives you some data of type ['a], provided the entity satisfies the query. *)
let rec get_ : type a. a query -> t -> a option =
 fun q e ->
  let open O in
  match q with
  | Seq (p, r) ->
      let* v1 = get_ p e and* v2 = get_ r e in
      Some (v1, v2)
  | Alt (p, r) -> (
      match get_ p e with
      | Some v -> Some (Either.left v)
      | None -> (
          match get_ r e with Some v -> Some (Either.right v) | None -> None))
  | q -> T.find (k q) e.components

let get = get_

let add (q : 'a query) (v : 'a) (e : t) : unit =
  log "adding %a to the components of %d" Query.pp q e.id;
  e.components <- T.add (k q) v e.components

let remove (q : 'a query) (e : t) : unit =
  e.components <- T.rem (k q) e.components

let compare e1 e2 = compare e1.id e2.id
