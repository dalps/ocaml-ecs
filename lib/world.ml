open Utils
open Component
module EntitySet = CCSet.Make (Entity)
module E = Entity
module Es = EntitySet

type t = { mutable entities : EntitySet.t; id_ref : int ref }

let create () : t = { entities = EntitySet.empty; id_ref = ref 0 }

(* The world is responsible for managing entity IDs. *)
let create_entity w : E.t =
  let id = !(w.id_ref) in
  incr w.id_ref;
  let e = E.create id in
  w.entities <- Es.add e w.entities;
  e

module Make () = struct
  let w = create ()
  let create_entity () = create_entity w

  let fold (f : 'acc -> E.t -> 'a -> unit) (acc : 'acc) (q : 'a query) =
    Es.fold
      (fun e acc -> E.get q e |> O.map_or ~default:acc (f acc e))
      w.entities

  let iterate (f : E.t -> 'a -> unit) (q : 'a query) =
    Es.iter (fun e -> E.get q e |> O.iter (f e)) w.entities

  let ( let$ ) (type a) (q : a query) (f : E.t * a -> unit) =
    iterate (CCFun.curry f) q

  (** Returns the subset of entities that match the given query. *)
  let subset (q : 'a query) : Es.t = Es.filter (E.get q >> O.is_some) w.entities
end
