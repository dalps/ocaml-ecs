open Ecs
open Query
open Utils

module Sprite = struct
  type t = { pos : int * int; size : int }
end

module Health = struct
  type t = { hp : int }
end

(* Let's define new components by extending the query type. Conceptually, we're adding a new column to the component table of every entity. *)

type 'a query += Sprite : Sprite.t query
type 'a query += Health : Health.t query

module MyWorld = World.Make ()

let () =
  let e1 = MyWorld.create_entity () in

  Entity.add Sprite { pos = (0, 0); size = 0 } e1;
  Entity.add Health { hp = 5 } e1;

  let e2 = MyWorld.create_entity () in
  Entity.add Health { hp = 0 } e2;

  log "there are %d entities" (World.EntitySet.cardinal MyWorld.w.entities);

  let q1 = Sprite & Health in
  MyWorld.Q.iterate
    (fun e (Sprite.{ pos = x, y; size }, h) ->
      log "entity %d is at (%d,%d) and has %d health points." e.id x y
        h.Health.hp)
    q1;

  let q2 = Health in
  MyWorld.Q.iterate
    (fun e h ->
      log "entity %d: %s" e.id
        (L.init h.Health.hp (fun _ -> {|\u{2665}|}) |> String.concat ""))
    q2;

  let s1 = MyWorld.Q.subset q1 in
  log "length of q1: %d entities" (World.EntitySet.cardinal s1);

  let s2 = MyWorld.Q.subset q2 in
  log "length of q2: %d entities" (World.EntitySet.cardinal s2);

  log "there are %d entities" (World.EntitySet.cardinal MyWorld.w.entities)
