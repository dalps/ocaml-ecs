open Ecs
open Component
open Utils

type sprite = { mutable pos : int * int; size : int }
type health = { mutable hp : int }

(* Component definition. Conceptually, we're adding a new column to the component called [Sprite.Id] table of every entity. *)
module Sprite = Component.Make (struct
  type t = sprite
end)

(* New components tags for use in queries are defined by extending the type [query] with the [Id] tag of the component. *)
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
let q3 = Com (module Health)

open MyWorld

module DamageSystem : System.SYSTEM = struct
  let query = Health & Sprite

  let knockback (sprite : sprite) =
    let cur_x, cur_y = sprite.pos in
    sprite.pos <- (cur_x - 5, cur_y)

  let update (_ : int) =
    let$ e, (h, sprite) = query in
    h.hp <- h.hp - 1;
    knockback sprite
end

let query_health () =
  let$ e, { hp } = q2 in
  log "entity %d: %s" e.eid
    (L.init hp (fun _ -> spr "\u{2665}") |> String.concat "")

let query_sprite () =
  MyWorld.iterate
    (fun e (Sprite.{ pos = x, y; size }, h) ->
      log "entity %d is at (%d,%d) and has %d health points." e.eid x y h.hp)
    q1

let%expect_test "create and query two entities about two components" =
  (* log "q1: %a" pp q1;
  log "q2: %a" pp q2; *)
  Entity.add (module Sprite) { pos = (0, 0); size = 10 } e1;
  Entity.add (module Health) { hp = 5 } e1;

  log "e1 has %d components" (Entity.size e1);

  Entity.add (module Health) { hp = 3 } e2;

  log "e2 has %d components" (Entity.size e2);
  log "there are %d entities" (World.EntitySet.cardinal MyWorld.w.entities);

  query_sprite ();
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

  (* should have no effect because right now e1 lacks Health, e2 lacks Sprite, while the system looks for the conjuction. *)
  DamageSystem.update 0;

  log "adding Sprite to e2...";
  Entity.add (module Sprite) { pos = (7, 42); size = 10 } e2;

  log "inflicting 1 damage to all...";
  DamageSystem.update 0;

  query_health ();
  query_sprite ();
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
    adding Sprite to e2...
    inflicting 1 damage to all...
    entity 1: ♥♥
    entity 1 is at (2,42) and has 2 health points.
    |}]
