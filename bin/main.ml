open Ecs
open Query
open Utils

type sprite = { pos : int * int; size : int }
type health = { hp : int }

module Sprite = Component.Make (struct
  type t = sprite
end)

type _ cid += Sprite = Sprite.Id

module Health = Component.Make (struct
  type t = health
end)

type _ cid += Health = Health.Id

(* Let's define new components by extending the query type. Conceptually, we're adding a new column to the component table of every entity. *)

module MyWorld = World.Make ()

let () =
  let e1 = MyWorld.create_entity () in

  Entity.add (module Sprite) { pos = (0, 0); size = 10 } e1;
  Entity.add (module Health) Health.{ hp = 5 } e1;

  log "e1 has %d components" (Entity.size e1);

  let e2 = MyWorld.create_entity () in
  Entity.add (module Health) { hp = 3 } e2;

  log "e2 has %d components" (Entity.size e2);

  log "there are %d entities" (World.EntitySet.cardinal MyWorld.w.entities);

  (* let%query q1 = Sprite & Health & Health in *)
  (* let q1 = [%comp Sprite & Health & Health] in *)
  (* let q1 = [%comp Sprite] & [%comp Health] & [%comp Health] in *)
  let q1 = ~!Sprite & ~!Health in
  MyWorld.Q.iterate
    (fun e (Sprite.{ pos = x, y; size }, h) ->
      log "entity %d is at (%d,%d) and has %d health points." e.eid x y h.hp)
    q1;

  let q2 = ~!Health in
  let query_health () =
    MyWorld.Q.iterate
      (fun e h ->
        log "entity %d: %s" e.eid
          (L.init h.hp (fun _ -> spr "\u{2665}") |> String.concat ""))
      q2
  in

  query_health ();

  let s1 = MyWorld.Q.subset q1 in
  log "length of q1: %d entities" (World.EntitySet.cardinal s1);

  let s2 = MyWorld.Q.subset q2 in
  log "length of q2: %d entities" (World.EntitySet.cardinal s2);

  log "there are %d entities" (World.EntitySet.cardinal MyWorld.w.entities);

  Entity.remove (module Health) e1;
  Entity.remove (module Health) e2;
  let s2 = MyWorld.Q.subset q2 in
  log "length of q2: %d entities" (World.EntitySet.cardinal s2);

  query_health ();

  Entity.add (module Health) { hp = 3 } e2;

  query_health ()
