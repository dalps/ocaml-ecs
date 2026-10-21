module Make (Component : sig
    (** The data carried by the component. It can be a primitive type, a record, tuple, object, variant etc. *)
  type t
  (** The way you refer to the component in queries. *)
  type tag
end) =
struct
  module ComponentSet = Set.Make (Component)
  module EntitySet = Set.Make (Entity)



  let components = ComponentSet.empty

  module Entity = struct

  end

  module Query = struct end

  module World = struct
    let query (components : Component.t list) : Query.t = _
  end
end
