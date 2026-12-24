(** Component deriver for type definitions. Example:
    {[
      type sprite = { .. } [@@deriving component]
    ]}

    The output component module and the corresponding query tag is named after
    the input type's name capitalized, unless otherwise specified with the
    [~name] option. *)

open Utils
open Ppxlib
module B = Ast_builder.Default

let name = "component"
let _args () = Deriving.Args.(empty +> arg "name" (estring __))

let generate_component_and_tag (name : label loc) loc : structure =
  let module B = Ast_builder.Make (struct
    let loc = loc
  end) in
  let lident = B.Located.lident name.txt in
  let type_ =
    B.type_declaration ~name:(B.Located.mk "t") ~params:[] ~private_:Public
      ~kind:Ptype_abstract ~cstrs:[]
      ~manifest:(Some (B.ptyp_constr lident []))
  in
  let uname = B.Located.map CCString.capitalize_ascii name in
  let oname = B.Located.map O.some uname in
  let component =
    B.pstr_module
    @@ B.module_binding ~name:oname
         ~expr:
           (B.pmod_apply
              (B.pmod_ident (B.Located.lident "Ecs.Component.Make"))
              (B.pmod_structure [ B.pstr_type Nonrecursive [ type_ ] ]))
  in
  let tag =
    B.pstr_typext
    @@ B.type_extension
         ~path:(B.Located.lident "Ecs.Query.t")
         ~params:[ (B.ptyp_any, (NoVariance, NoInjectivity)) ]
         ~constructors:
           [
             B.extension_constructor ~name:uname
               ~kind:(Pext_rebind (B.Located.lident (spr "%s.Id" uname.txt)));
           ]
         ~private_:Public
  in
  [ component; tag ]

let generate_components ~ctxt (_rec_flag, type_declarations) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  L.map
    (fun (td : type_declaration) ->
      match td with
      | { ptype_name; _ } -> generate_component_and_tag ptype_name loc)
    type_declarations
  |> L.concat

(** Takes a type declaration, for instance [type health = { mutable hp : int }],
    and appends the following two items:
    {[
    module Health = Component.Make (struct
      type t = health
    end)

    type _ query += Health = Health.Id
    ]} *)
let generator = Deriving.Generator.V2.make_noarg generate_components

let deriver = Deriving.add name ~str_type_decl:generator
