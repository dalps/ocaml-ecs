open Utils
open Component

module Make () = struct
  module EntitySet = Set.Make (Entity)
  module Entity = Entity
  module E = Entity
  module ESet = EntitySet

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
