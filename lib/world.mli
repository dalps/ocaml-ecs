open Component
open Entity
module EntitySet : module type of Set.Make (Entity)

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
  (** Binding operator for [iterate]. *)

  val subset : 'a query -> EntitySet.t
  (** Get the current subset of entities that satisfy the query. *)
end

module Make () : WORLD
