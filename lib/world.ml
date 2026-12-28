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

  let spawn ?name () =
    let e = E.create ?name (uid ()) in
    entities := ESet.add e !entities;
    e

  let kill e = entities := ESet.remove e !entities
  let exists e = ESet.mem e !entities

  let fold f acc q =
    ESet.fold
      (fun e acc -> match E.get q e with None -> acc | Some v -> f acc e v)
      !entities acc

  let iterate f q = ESet.iter (fun e -> E.get q e |> O.iter (f e)) !entities
  let ( let$ ) q f = iterate (fun e v -> f (v, e)) q
  let ( let& ) q f = iterate (fun e v -> f v e) q
  let ( and& ) = Query.( & )
  let subset q = ESet.filter (E.get q >> O.is_some) !entities
  let size () = ESet.cardinal !entities
end
