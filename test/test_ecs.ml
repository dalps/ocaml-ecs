open Ecs
open Utils

type sprite = { mutable pos : int * int; size : int }

(* Component registration is done through [Component.Make]. This adds a new column to the component table of every entity called [Sprite.Id]. *)
module Sprite = Component.Make (struct
  type t = sprite
end)

(* The query type can be extended with a convenience tag to refer to the component more succintly in queries (see other options below). *)
type _ Query.t += Sprite = Sprite.Id

(* The deriver PPX makes registering new components easy. *)
type health = { mutable hp : int } [@@deriving component]

module MyWorld = World.Make ()

let e1 = MyWorld.spawn ()
let e2 = MyWorld.spawn ()

open Query

let q1 = Sprite & Health
let q2 = Health

(* Three equivalent ways to refer to the same component. *)
let _ = ~!(module Sprite)
let _ = Sprite.Id
let _ = Sprite

open MyWorld

module DamageSystem : SYSTEM = struct
  let query = Health & Sprite

  let knockback (sprite : sprite) =
    let cur_x, cur_y = sprite.pos in
    sprite.pos <- (cur_x - 5, cur_y)

  let update (_ : int) =
    let$ (h, sprite), e = query in
    h.hp <- h.hp - 1;
    knockback sprite
end

let query_health () =
  let$ { hp }, e = q2 in
  log "entity %a: %s" Entity.pp e
    (L.init hp (fun _ -> spr "\u{2665}") |> String.concat "")

let query_sprite () =
  MyWorld.iterate
    (fun e (Sprite.{ pos = x, y; size }, h) ->
      log "entity %a is at (%d,%d) and has %d health points." Entity.pp e x y
        h.hp)
    q1

let%expect_test "create and query two entities about two components" =
  (* log "q1: %a" pp q1;
  log "q2: %a" pp q2; *)
  Entity.add (module Sprite) { pos = (0, 0); size = 10 } e1;
  Entity.add (module Health) { hp = 5 } e1;

  log "e1 has %d components" (Entity.size e1);

  Entity.add (module Health) { hp = 42 } e2;
  Entity.add (module Health) { hp = 7 } e2;
  Entity.add (module Health) { hp = 3 } e2;

  log "e2 has %d components" (Entity.size e2);
  log "there are %d entities" (MyWorld.size ());

  query_sprite ();
  query_health ();

  let s1 = MyWorld.subset q1 in
  log "length of q1: %d entities" (EntitySet.cardinal s1);

  let s2 = MyWorld.subset q2 in
  log "length of q2: %d entities" (EntitySet.cardinal s2);

  log "there are still %d entities" (MyWorld.size ());

  log "removing health component from both entities...";
  Entity.remove (module Health) e1;
  Entity.remove (module Health) e2;

  let s2 = MyWorld.subset q2 in

  log "length of q2: %d entities" (EntitySet.cardinal s2);
  query_health ();

  log "adding it back to e2...";
  Entity.add (module Health) { hp = 3 } e2;
  query_health ();

  (* should have no effect because right now e1 lacks Health, e2 lacks Sprite, while the system looks for the conjuction. *)
  DamageSystem.update 0;

  (* same ^ *)
  (let& p = Sprite and& h = Health and& q = Sprite in
   fun e -> log "%a, %d, %d, %d" Entity.pp e p.size h.hp q.size);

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

let pp_sprite out ({ pos = x, y; size } : sprite) =
  pf out "{(%d,%d); %d}" x y size

let%expect_test
    "entities may not be shared between worlds while components may be" =
  let module W1 = World.Make () in
  let module W2 = World.Make () in
  let e1 = W1.spawn ~name:"foo" () in
  let e2 = W2.spawn ~name:"bar" () in
  let s = { pos = (0, 1); size = 42 } in
  W1.Entity.add (module Sprite) s e1;
  (* W2.Entity.add (module Sprite) { pos = (0,1); size = 42 } e1; (* error *) *)
  W2.Entity.add (module Sprite) s e2;
  (let$ spr, e = Sprite in
   log "%a" pp_sprite spr);
  W1.(
    let$ spr, e = Sprite in
    log "%a's sprite: %a" Entity.pp e pp_sprite spr;
    spr.pos <- (37, 7));
  W2.(
    let$ spr, e = Sprite in
    log "%a's sprite: %a" Entity.pp e pp_sprite spr);
  (* The mutation is visible in the other world. We have an ownership problem! *)
  [%expect
    {|
    {(0,0); 10}
    {(2,42); 10}
    foo0's sprite: {(0,1); 42}
    bar0's sprite: {(37,7); 42}
    |}]
