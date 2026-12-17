type 'a query = ..

type 'a query +=
  | Seq : 'a query * 'b query -> ('a * 'b) query
  | Alt : 'a query * 'b query -> ('a, 'b) Either.t query

let ( & ) q1 q2 = Seq (q1, q2)
let ( / ) q1 q2 = Alt (q1, q2)

type 'a query += Int : int query
type 'a query += String : string query

(* let rec compare (q1 : 'a query) (q2 : 'b query) =
  match (q1, q2) with Seq (a, b), Seq (c, d) -> compare a c + compare b d
  | (_, _) *)

module Sprite = struct
  type t = { pos : int * int; size : int }
end

module Health = struct
  type t = { hp : int }
end

type 'a query +=
  | Sprite :
      Sprite.t
      query (* adding a column to the component table of every entity *)

type 'a query += Health : Health.t query

let table : ('a query, 'a) Hashtbl.t = Hashtbl.create 99
let list : ('a query * 'a) list = [ (Health, { hp = 0 }) ]

module Table = Hmap.Make (struct
  type 'a t = 'a query
end)

(* module Table = Map.Make (struct
  type t = int query

  let compare = compare
end) *)

let map : ('a query * 'a) list = [ (Health, { hp = 0 }) ]
let q0 = Int & String
let q1 = Int & (String / Int / Int)
let q2 = Health

let _ =
  Hashtbl.add table Health { hp = 0 };
  (* Hashtbl.add table Sprite _; *)
  (* uh-oh: the table's type is monomorphic *)
  match q2 with
  | Health -> q2
  | c -> c

let _ =
  let open Table in
  let table : Table.t = Table.empty in
  Table.add (Key.create Health) { hp = 0 } table |> ignore;
  Table.add (Key.create Sprite) { pos = (1, 1); size = 0 } table

module Render (W : WORLD) = struct
  let sprites = W.query Sprite
  let update (dt : int) = W.iterate (fun sprite e -> ()) query
end
(*
export class Render {
  sprites: Query;

  constructor(public world: World) {
    this.sprites = this.world.query(Sprite);
  }

  update() {
    [
      LayerName.Unicorn,
      LayerName.Projectiles,
      LayerName.Particles,
      LayerName.Game,
      LayerName.Scores,
    ].forEach((l) => Stage.clearLayer(l));

    this.sprites.iterate((entity, sprite: Sprite) => {
      sprite.draw(entity);
    });
  }
}


*)
