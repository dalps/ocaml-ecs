(** The functionality of this library is accessible through the
    [[@@deriving components]] attribute for type declarations. Other than that,
    the interface is intentionally empty. *)

(** {1 Usage}
    You can add the attribute [[@@deriving components]] to any {i concrete} data
    type definition to derive a component from it:

    {[
    type health = { mutable hp : int } [@@deriving component]
    ]}

    {1 Details}

    Behind the scenes, the PPX rewriter appends the following two sibling
    structure items immediately below the type declaration. You won't see these
    items in your code, but they become visible in the rest of the parent
    module:

    {[
    module Health = Component.Make (struct
      type t = health
    end)
    (* item (1) *)

    type _ query += Health = Health.Id (* item (2) *)
    ]}

    {2 Component modules}

    Item (1) defines the {b component's module}. This is how you refer to the
    component when you add it to or remove it from an entity. For example, this
    is the signature of [Entity.add]:

    {[
    val add : 'a Component.t -> 'a -> Entity.t -> unit
    ]}

    ['a Component.t] is the type family of component modules. The [Health]
    module is a member of this family with type [health Component.t]. You bind the [Health] component to a value inside an entity [e] by referring to the component module using a
    {{:https://ocaml.org/manual/5.5/firstclassmodules.html#s:first-class-modules}packed
     module expression}. So, an example application looks like:

    {[
    Entity.add (module Health) { hp = 5 } e
    ]}

    Removing the [Health] component from [e] dissolves the binding and [e] will not respond to queries for [Health] anymore:

    {[
    Entity.remove (module Health) e
    ]}

    {3 Updating a component's value}

    You have two options:

    - You can use mutable record fields, like we did in the [Health] example, so that the same value is reused. You should be careful not to share this value, by binding it, for example, to a different entity, or ownership problems will arise.
    - You can replace the value of the component by calling [Entity.add] again and bind [Health] to a new value. The previous binding will be forgotten.

    {2 Component tags}

    Item (2) defines the {b component's tag}. This is done by extending the
    [query] extensible variant type with a new constructor called [Health] that
    will represent the associated [Health] component module in queries. In a way, the tag
    {i puns} the module expression [(module Health)] resulting in a
    cleaner DSL.

    You can use this tag to build query expressions or combine it with other
    tags to formulate complex queries. All query expressions belong to type
    family ['a Query.t]. The [Health] constructor is a member of this family
    with type [health Query.t].

    Query expressions can be {i run} either on entities or the world to get
    values of one or more components at the same time.

    [Entity.get] lets you run a query on an entity. Its signature is:

    {[
    val get : 'a Query.t -> t -> 'a option
    ]}

    In this example we run a query for the [Health] component on an entity [e]
    and unpack the result:

    {[
    match Entity.get Health e with
    | None -> Format.printf "Entity %a has no health." Entity.pp e
    | Some { hp } -> Format.printf "Entity %a has %d hearts." Entity.pp e hp
    ]}

    Another application of the tag is within queries directed to the world. Here we employ the
    tag to query the world for all entities with a [Health] component:

    {[
    MyWorld.iterate
      (fun e { hp } -> Format.printf "Entity %a has %d hearts." Entity.pp e hp)
      Health
    ]}

    The previous example can be rewritten equivalently using the [let$] operator
    (requires opening [MyWorld] first):

    {[
    let$ { hp }, e = Health in
    Format.printf "Entity %a has %d hearts." Entity.pp e hp
    ]} *)
