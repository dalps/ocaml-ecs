open Utils
open Component
module EntitySet = Set.Make (Entity)
module E = Entity
module ESet = EntitySet

module type WORLD = sig
  val create_entity : unit -> Entity.t
  (** Instantiate a new empty entity. *)

  val size : unit -> int
  (** Get the current number of entities. *)

  val fold : ('acc -> Entity.t -> 'a -> 'acc) -> 'acc -> 'a query -> 'acc
  (** Fold over the entities that satisfy the query. *)

  val iterate : (Entity.t -> 'a -> unit) -> 'a query -> unit
  (** Iterate a function on the entities that satisfy the query. The function is
      provided the entity and the result of the query. *)

  val ( let$ ) : 'a query -> (Entity.t * 'a -> unit) -> unit
  (** Binding operator for [iterate]. Usage example:
      {[
      let$ e, (h, sprite) = Health & Sprite in
      h.hp <- h.hp - 1;
      knockback sprite
      ]} *)

  val subset : 'a query -> EntitySet.t
  (** Get the current subset of entities that satisfy the query. *)
end

module Make () : WORLD = struct
  let uid =
    let r = ref (-1) in
    fun () ->
      incr r;
      !r

  let entities = ref EntitySet.empty

  let create_entity () : E.t =
    let e = E.create (uid ()) in
    entities := ESet.add e !entities;
    e

  let fold f acc q =
    ESet.fold
      (fun e acc -> E.get q e |> O.map_or ~default:acc (f acc e))
      !entities acc

  let iterate f q = ESet.iter (fun e -> E.get q e |> O.iter (f e)) !entities
  let ( let$ ) q f = iterate (CCFun.curry f) q
  let subset q = ESet.filter (E.get q >> O.is_some) !entities
  let size () = ESet.cardinal !entities
end
