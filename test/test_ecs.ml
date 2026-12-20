open Ecs
open Component
open Utils

type sprite = { pos : int * int; size : int }
type health = { mutable hp : int }

(* New components are defined by extending the type [cid]. Conceptually, we're adding a new column to the component table of every entity. *)

module Sprite = Component.Make (struct
  type t = sprite
end)

type _ query += Sprite = Sprite.Id

module Health = Component.Make (struct
  type t = health
end)

type _ query += Health = Health.Id

module MyWorld = World.Make ()

let e1 = MyWorld.create_entity ()
let e2 = MyWorld.create_entity ()

open Query.Build

let q1 = Sprite & Health
let q2 = Health

module RenderSystem = struct
  (* let sprites = MyWorld.query Sprite *)
  let sprites = Sprite
  let render _ _ = failwith "dummy"

  let update (dt : int) =
    MyWorld.iterate (fun e { pos; size } -> render pos size) sprites
end

module DamageSystem = struct
  let query = Sprite & Health
  let shake _ = failwith "violently shake"

  let update (dt : int) =
    MyWorld.iterate
      (fun t (sprite, h) ->
        h.hp <- h.hp - 1;
        shake sprite)
      query
end

let query_health () =
  MyWorld.iterate
    (fun e h ->
      log "entity %d: %s" e.eid
        (L.init h.hp (fun _ -> spr "\u{2665}") |> String.concat ""))
    q2

let%expect_test "create and query two entities about two components" =
  (* log "q1: %a" pp q1;
  log "q2: %a" pp q2; *)
  Entity.add (module Sprite) { pos = (0, 0); size = 10 } e1;
  Entity.add (module Health) { hp = 5 } e1;

  log "e1 has %d components" (Entity.size e1);

  Entity.add (module Health) { hp = 3 } e2;

  log "e2 has %d components" (Entity.size e2);
  log "there are %d entities" (World.EntitySet.cardinal MyWorld.w.entities);

  MyWorld.iterate
    (fun e (Sprite.{ pos = x, y; size }, h) ->
      log "entity %d is at (%d,%d) and has %d health points." e.eid x y h.hp)
    q1;

  query_health ();

  let s1 = MyWorld.subset q1 in
  log "length of q1: %d entities" (World.EntitySet.cardinal s1);

  let s2 = MyWorld.subset q2 in
  log "length of q2: %d entities" (World.EntitySet.cardinal s2);

  log "there are still %d entities"
    (World.EntitySet.cardinal MyWorld.w.entities);

  log "removing health component from both entities...";
  Entity.remove (module Health) e1;
  Entity.remove (module Health) e2;

  let s2 = MyWorld.subset q2 in

  log "length of q2: %d entities" (World.EntitySet.cardinal s2);
  query_health ();

  log "adding it back to e2...";
  Entity.add (module Health) { hp = 3 } e2;
  query_health ();
  [%expect
    {|
    e1 has 2 components
    e2 has 1 components
    there are 2 entities
    entity 0 is at (0,0) and has 5 health points.
    entity 0: ♥♥♥♥♥
    entity 1: ♥♥♥
    length of q1: 1 entities
    length of q2: 2 entities
    there are still 2 entities
    removing health component from both entities...
    length of q2: 0 entities
    adding it back to e2...
    entity 1: ♥♥♥
    |}]
