(lang dune 3.22)

(name ecs)

(generate_opam_files true)

(source
 (codeberg dalps/ocaml-ecs))

(documentation "https://dalps.codeberg.page/ocaml-ecs/")

(authors "Federico Dal Pio Luogo")

(maintainers "Federico Dal Pio Luogo")

(license MIT)

(package
 (name ecs)
 (synopsis "Entity-Component-System engine for OCaml")
 (description
  "This library enables the [Entity-Component-System](https://en.wikipedia.org/wiki/Entity_component_system) programming pattern in OCaml.\n\nComponents are type keys that can be dynamically bound to values within entities. Entities hold the values of their current set of components and these values can be accessed in a type-safe manner by means of queries. Systems are functions that actively query the world for interesting combinations of components and transform the world's entities over time.\n\nA PPX `[@@deriving component]` is also provided to easily derive components from type declarations.")
 (depends
  ("ocaml"
   (>= "4.14"))
  ppxlib
  (ppx_expect :with-test))
 (tags
  ("ECS" "gamedev")))
