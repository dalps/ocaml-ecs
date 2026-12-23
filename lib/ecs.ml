(* Barrel module to expose only user-facing functionality. *)

module type COMPONENT = Component.COMPONENT

module Component = struct
  module type INFO = Component.INFO

  type !'a t = (module COMPONENT with type t = 'a)

  type 'a query = 'a Component.query = ..
  (** This variant type is extended every time a new component is created with
      [Make], and also when a {i query tag} is bound to an existing component.
  *)

  (** Register a new component for a concrete data type. *)
  module Make : functor (I : INFO) -> COMPONENT with type t = I.t =
    Component.Make
end

module Query : sig
  (** This module extends queries with a few combinators to query combinations
      of components on entities. *)

  type 'a t = 'a Component.query = ..
  (** An alias for ['a Component.query]. *)

  val ( & ) : 'a t -> 'b t -> ('a * 'b) t
  (** An entity satisfies [C & D] if it holds both components [C] and [D].

      The result of running this query can be unpacked as a pair.

      Right-associative. *)

  val ( * ) : 'a t -> 'b t -> ('a * 'b) t
  (** An entity satisfies [C * D] if it holds both components [C] and [D].

      The result of running this query can be unpacked as a pair.

      Left-associative. *)

  val ( / ) : 'a t -> 'b t -> ('a, 'b) Either.t t
  (** An entity satisfies [C / D] if it holds either the component [C] or the
      component [D].

      The result of running this query should be matched against [Either.Left]
      and [Either.Right]. *)

  val ( ~! ) : 'a Component.t -> 'a t
  (** Lift a component {i module} [C] to a query, like this: [~!(module C)].
      Despite the verbosity, this is slightly more efficient than using
      component tags. *)
end =
  Query

module type SYSTEM = sig
  val update : int -> unit
end

module type ENTITY = sig
  type t

  val get : 'a Query.t -> t -> 'a option
  (** [get q e] is [Some v] where [v : 'a] if [e] satisfies the query [q],
      [None] otherwise. *)

  val add : 'a Component.t -> 'a -> t -> unit
  (** [add (module C) v e] adds the component [C] with value [v] to [e]. *)

  val remove : 'a Component.t -> t -> unit
  (** [remove (module C) e] removes the component [C] from [e]. *)

  val size : t -> int
  (** [size e] is the number of components that currently comprise [e]. *)

  val compare : t -> t -> int
  (** Entity comparison. *)

  val pp : Format.formatter -> t -> unit
end

module type WORLD = sig
  open Component
  module Entity : ENTITY
  module EntitySet : Set.S with type elt = Entity.t

  val spawn : ?name:string -> unit -> Entity.t
  (** Instantiate a new empty entity. A name may be assigned for debugging. *)

  val kill : Entity.t -> unit
  (** Remove an entity from the world. *)

  val exists : Entity.t -> bool
  (** Test if the entity belongs to the world.

      If you are storing a reference to an entity inside a component, you should
      test its existence before doing anything meaningful with it. *)

  val size : unit -> int
  (** Get the current number of entities. *)

  val fold : ('acc -> Entity.t -> 'a -> 'acc) -> 'acc -> 'a Query.t -> 'acc
  (** Fold over the entities that satisfy the query. *)

  val iterate : (Entity.t -> 'a -> unit) -> 'a Query.t -> unit
  (** Iterate a function on the entities that satisfy the query. The function is
      provided the entity and the result of the query. *)

  val ( let$ ) : 'a Query.t -> (Entity.t * 'a -> unit) -> unit
  (** Binding operator for [iterate]. Usage example:
      {[
      let$ e, (h, sprite) = Health & Sprite in
      h.hp <- h.hp - 1;
      knockback sprite
      ]} *)

  val subset : 'a Query.t -> EntitySet.t
  (** Gather the entities that currently satisfy the query. *)
end

module World = struct
  (** A world hosts entities. Entities may not be shared among worlds created
      with different calls to [Make], the type checker will enforce this. *)

  (** Generate a new world. *)
  module Make : functor () -> WORLD = World.Make
end
