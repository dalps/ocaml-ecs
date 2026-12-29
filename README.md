# ECS for OCaml

This library aims to support the [Entity-Component-System](https://en.wikipedia.org/wiki/Entity_component_system) programming pattern in OCaml.

## Overview

Components are wrappers around type declarations implemented with first-class modules. They encode *type identifiers* which you can add and remove dynamically to Entities.

Entities carry the runtime values of their current set of components. Entities are effectively heterogenous maps whose keys are components: you can use a component to index into an entity to get the value for that component's type, for that entity.

Systems run *queries* on the world to filter out entities with the required components and get their values at the same time. Then they can destructure the query's result and eventually mutate the values or use them to alter other entities in the world.

Queries have type `'a query`, where the parameter `'a` is the type of the result of running the query. The parameter `'a` grows as you combine components together to form complex queries with the provided infix operators.

Moreover, the `_ query` type can be extended with *component tags* to conveniently refer to a component's module by a constructor (this is done automatically by our PPX deriver, see below), so for example you can write `Sprite & Health` for an `(sprite * health) query`.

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

  (* The [iterate] method runs a query on all the entites in the world that satisfy it: *)
  MyWorld.iterate
  (fun e (Sprite.{ pos = x, y; size }, h) ->
    Format.printf "entity %a is at (%d,%d) and has %d health points." Entity.pp e x y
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

  let knock_back (sprite : sprite) =
    let cur_x, cur_y = sprite.pos in
    sprite.pos <- (cur_x - 5, cur_y)

  let update (_dt : int) =
    let$ (h, sprite), e = query in
    h.hp <- h.hp - 1;
    knock_back sprite
end

(* Systems are usually gathered in a pipeline. The application's loop then iterates through this pipeline, calling each system's [update] method with a time delta to evolve the application's state over time. *)
let pipeline : (module SYSTEM) array =
  [|
    (module DamageSystem);
    (* other systems... *)
  |]

let loop () =
  while not (should_stop ()) do
    let dt = get_time_delta () in
    Array.iter (fun (module S : SYSTEM) -> S.update dt) pipeline
  done
```

Also see the library's [documentation](https://dalps.codeberg.page/ocaml-ecs/ecs/index.html).

The [demos](demos/whacaml/) directory contains a more concrete example of a game employing `ecs` for its logic.

### Acknowledgments

The library's interface and overall project are inspired by [js13k-ecs](https://github.com/kutuluk/js13k-ecs). Using it to build a JavaScript game for js13k 2026 was great, but there was little type safety: my game would often crash because I was wrongly unpacking the results of my queries, and I couldn't get TypeScript to report anything other than `any` for their type. Thus the motivation to recreate its functionality in OCaml and exploit its powerful type inference to obtain type-safe queries.

The typing tricks required to make it possible have been drawn mainly from the source code of the [Type](https://github.com/ocaml/ocaml/blob/bd4235a623482995297843228e8ec1b057f714c6/stdlib/type.ml) standard library module and the [hmap](https://ocaml.org/p/hmap/latest) library.
