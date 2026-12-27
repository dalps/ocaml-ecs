# ECS for OCaml

This library aims to support the [Entity-Component-System](https://en.wikipedia.org/wiki/Entity_component_system) programming pattern in OCaml.

Components are wrappers around type declarations, and they encode *type identifiers* which you can add and remove dynamically to Entities. Entities carry the runtime values of their current set of components. Systems can perform *queries* on the world's entities to retrieve the values of components of interest to then transform these values or use them to alter other entities in the world. Queries have type `'a query`, where the parameter `'a` is the type of the result of running the query on some entity or the world. The parameter `'a` grows as you add components to the query with the provided infix operators. Moreover, the `_ query` type can be extended with *component tags* to conveniently refer to a component's module by a constructor (this is done automatically by our PPX deriver, see below), so for example you can write `Sprite & Health` for an `(sprite * health) query`.

### PPX deriver

The library also exposes a [PPX](https://ocaml.org/docs/metaprogramming) named `ecs.ppx` to easily derive components from `type` declarations decorated with `[@@deriving component]`.

Add this line to a dune file to enable it:

```
(preprocess (pps ecs.ppx))
```

Using the PPX deriver is the recommended method of registering new components into the engine.

## Usage

```ocaml
(* Declaring components: *)
type sprite = { mutable pos : int * int; size : int } [@@deriving component]
type health = { mutable hp : int } [@@deriving component]

(* Instatiating a new world and populating it with empty entities: *)
module MyWorld = World.Make ()

let e1 = MyWorld.spawn ()
let e2 = MyWorld.spawn ()

let () =
  (* Adding components alongside values to entities: *)
  Entity.add (module Sprite) { pos = (0, 0); size = 10 } e1;
  Entity.add (module Health) { hp = 5 } e1;

  (* The [iterate] method runs a query on all the entites in the world that satisfy it *)
  MyWorld.iterate
  (fun e (Sprite.{ pos = x, y; size }, h) ->
    log "entity %a is at (%d,%d) and has %d health points." Entity.pp e x y
      h.hp)
  (Health & Sprite)

(* Systems may take shape in modules with a stateful [update] method.
Note: right now the library does not impose an interface on systems for the sake of generality, so it's up to you what a system is.
A Systems API may be added in the future to help reduce boilerplate code or solve dependency problems. *)
module type SYSTEM = sig
  val update : int -> unit
end

(* An instance of [SYSTEM] that runs a query on the world using the [let$] binding operator exported by [MyWorld]. *)
module DamageSystem = struct
  let query = Health & Sprite

  let knockback (sprite : sprite) =
    let cur_x, cur_y = sprite.pos in
    sprite.pos <- (cur_x - 5, cur_y)

  let update (_dt : int) =
    let$ (h, sprite), e = query in
    h.hp <- h.hp - 1;
    knockback sprite
end

(* Systems are usually gathered in a pipeline. The application's loop then iterates through this pipeline, calling each system's [update] method with a time delta to evolve the application's state. *)
let pipeline : (module SYSTEM) array =
  [|
    (module DamageSystem);
    (* other systems... *)
  |]

let loop () =
  while not (should_stop ()) do
    let dt = get_time () in
    Array.iter (fun (module S : SYSTEM) -> S.update dt) pipeline
  done
```

The [demos](demos/whacaml/) directory contains a more concrete example of a game employing `ecs` for its logic.

