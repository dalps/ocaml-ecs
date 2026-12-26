open Ecs
open Raylib
module Ray = Raylib
module World = World.Make ()
open World
module O = CCOption
module V2 = Ray.Vector2

type position = Raylib.Vector2.t
and caml = unit
and drom = unit
and mallet = unit
and holed = int * int
and sprite = { mutable angle : float; draw : angle:float -> Entity.t -> unit }

and tween = {
  duration : float;
  mutable remaining : float;
  on_update : (Entity.t -> float -> unit) option;
  on_end : (Entity.t -> unit) option;
  next : tween option;
}
[@@deriving component]

let w_width = 800
let w_height = 500
let w_width_f = float_of_int w_width
let w_height_f = float_of_int w_height
let st = Random.get_state ()
let mole_interval = 0.4
let bonk_radius = 10.

let dummy_texture =
  Texture2D.create
    (TextureId.of_uint Unsigned.UInt.zero)
    0 0 0 PixelFormat.Compressed_astc_4x4_rgba

let caml_texture = ref dummy_texture
let drom_texture = ref dummy_texture
let mallet_texture = ref dummy_texture

let load_textures () =
  caml_texture := load_texture "./demos/whacaml/assets/google_noto_camel_2.png";
  drom_texture := load_texture "./demos/whacaml/assets/google_noto_camel_1.png";
  mallet_texture := load_texture "./demos/whacaml/assets/mallet.png"

let make_sprite ?(angle = 0.) draw : sprite = { angle; draw }

let make_tween ?on_update ?on_end ?next duration : tween =
  { duration; remaining = duration; on_update; on_end; next }

let interval ?on_update ?on_end duration : tween =
  let rec t =
    { duration; remaining = duration; on_update; on_end; next = Some t }
  in
  t

open World

module type SYSTEM = sig
  val update : dt:float -> unit
end

let ( let^ ) o f = O.iter f o
let apply_opt f x = match f with Some f -> f x | None -> ()
let apply_opt2 f x y = match f with Some f -> f x y | None -> ()
let lerp min max n = (min *. (1. -. n)) +. (max *. n)

(** [distribute a b n] evenly distributes [n] 1D points across the range
    \[[a],[b]\]. *)
let distribute min max subdivisions =
  Array.init subdivisions (fun i ->
      lerp min max (float_of_int i /. float_of_int subdivisions))

let grid subx suby minx miny maxx maxy =
  assert (minx < maxx && miny < maxy);
  let subx_f, suby_f = (float_of_int subx, float_of_int suby) in
  let dx = (maxx -. minx) /. subx_f *. 0.5 in
  let dy = (maxy -. miny) /. suby_f *. 0.5 in
  Array.init_matrix subx suby (fun i j ->
      let x = dx +. lerp minx maxx (float_of_int i /. subx_f) in
      let y = dy +. lerp miny maxy (float_of_int j /. suby_f) in
      V2.create x y)

let grid_of_rect subx suby rect =
  let minx, maxx = Rectangle.(x rect, width rect +. x rect) in
  let miny, maxy = Rectangle.(y rect, height rect +. y rect) in
  grid subx suby minx miny maxx maxy

let hole_rx = 50.
let hole_ry = 20.
let board_rect = Rectangle.create 0. 0. w_width_f w_height_f
let board_subx = 4
let board_suby = 3
let holes = grid_of_rect board_subx board_suby board_rect
let deg2rad = Float.pi /. 180.

let draw_board () =
  draw_rectangle_rec board_rect Color.brown;
  Array.iter
    (Array.iter (fun v -> draw_ellipse_v v hole_rx hole_ry Color.darkbrown))
    holes

let make_rectangle v1 v2 =
  let open V2 in
  Rectangle.create (x v1) (y v1) (x v2) (y v2)

let fact = 0.20

let get_texture_dims texture =
  (Texture.width texture |> float_of_int, Texture.height texture |> float_of_int)

let get_texture_center texture v =
  let size_x, size_y = get_texture_dims !mallet_texture in
  let s = V2.(scale (create size_x size_y) fact) in
  V2.(subtract v (scale s 0.5))

let draw_mallet ~angle e =
  let^ v = Entity.get Position e in
  let size_x, size_y = get_texture_dims !mallet_texture in
  let src_rec = Rectangle.create 0. 0. size_x size_y in
  let s = V2.(scale (create size_x size_y) fact) in
  let dst_rec = make_rectangle v s in
  let origin = V2.(scale s 0.5 |> add (create 20. 20.)) in
  draw_texture_pro !mallet_texture src_rec dst_rec origin angle Color.white

let draw_caml ~angle e =
  let^ v = Entity.get Position e in
  let v' = get_texture_center !caml_texture v in
  draw_texture_ex !caml_texture v' 0. fact Color.white
(* draw_circle_v v 5. Color.blue;
  draw_circle_v v' 5. Color.red *)

let draw_drom ~angle e =
  let^ v = Entity.get Position e in
  let v = get_texture_center !drom_texture v in
  draw_texture_ex !drom_texture v 0. fact Color.beige

let mallet =
  let e = spawn ~name:"mallet" () in
  Entity.add (module Position) (V2.zero ()) e;
  Entity.add (module Mallet) () e;
  Entity.add (module Sprite) (make_sprite draw_mallet) e;
  e

let ( && ) (t : tween) t' = { t with next = Some t' }

let mole_spawner =
  let e = spawn ~name:"mole_spawner" () in
  let spawn _ =
    let m = World.spawn () in
    (* Search a hole that's currently not busy, so moles don't overlap with each other. Do nothing if there's no such thing. *)
    let busy_holes = World.fold (fun acc _ coords -> coords :: acc) [] Holed in
    let free_holes =
      CCArray.foldi
        (fun acc i ->
          CCArray.foldi
            (fun acc j v ->
              if List.mem (i, j) busy_holes then acc else ((i, j), v) :: acc)
            acc)
        [] holes
    in
    let hole, hole_v =
      List.nth free_holes (Random.int (List.length free_holes))
    in
    let y = V2.y hole_v in
    Entity.add (module Holed) hole m;
    Entity.add (module Position) V2.(scale hole_v 1.) m;
    Entity.add
      (module Tween)
      (make_tween
         ~on_update:(fun e stage ->
           let^ v = Entity.get Position e in
           V2.set_y v (lerp y (y -. 20.) stage))
         0.2
      && make_tween 1.
      && make_tween
           ~on_update:(fun e stage ->
             let^ v = Entity.get Position e in
             V2.set_y v (lerp (y -. 20.) y stage))
           ~on_end:kill 0.2)
      m;
    let n = Random.int 2 = 0 in
    Entity.add
      (module Sprite)
      (make_sprite (if n then draw_caml else draw_drom))
      m;
    Entity.add (if n then (module Caml) else (module Drom)) () m
  in
  Entity.add (module Tween) (interval ~on_end:spawn mole_interval) e;
  e

module TweenSystem : SYSTEM = struct
  open CCFloat

  let update ~dt =
    let$ t, e = Tween in

    t.remaining <- t.remaining - dt;
    if t.remaining <= 0. then begin
      apply_opt2 t.on_update e 1.;
      apply_opt t.on_end e;
      (* reset the timer so that [t.next] or another run of [t] work correctly. *)
      t.remaining <- t.duration;
      match t.next with
      | Some t' -> Entity.add (module Tween) t' e
      | None -> Entity.remove (module Tween) e
    end
    else
      let stage = 1. - (t.remaining / t.duration) in
      apply_opt2 t.on_update e stage
end

let swing_angle = 90.

let swing_animation =
  make_tween
    ~on_update:(fun e stage ->
      let^ sprite = Entity.get Sprite e in
      sprite.angle <- stage *. swing_angle)
    0.1
  && make_tween
       ~on_update:(fun e stage ->
         let^ sprite = Entity.get Sprite e in
         sprite.angle <- (1. -. stage) *. swing_angle)
       0.2

module WhackSystem : SYSTEM = struct
  (** This system makes the mallet swing upon user clicks and eventually
      eliminates moles when the mallet is close enough. It features an instance
      of the [/] alternation query combinator. *)

  open World

  let update ~dt =
    if is_mouse_button_pressed MouseButton.Left then (
      let^ mallet_pos = Entity.get Position mallet in
      let$ (_, mole_pos), mole = Query.((Caml / Drom) & Position) in

      Entity.add (module Tween) swing_animation mallet;

      if V2.distance mallet_pos mole_pos < bonk_radius then begin
        Entity.add (module Tween) (make_tween ~on_end:kill 0.5) mole
      end)
end

module MouseSystem : SYSTEM = struct
  (** This system is responsible for making the mallet sprite follow the mouse
      cursor. *)

  open World

  let update ~dt =
    let$ (_, v), h = Query.(Mallet & Position) in
    let mv = get_mouse_position () in
    V2.(set_x v (x mv));
    V2.(set_y v (y mv))
end

module RenderSystem : SYSTEM = struct
  open World

  let update ~dt =
    begin_drawing ();
    clear_background Color.white;

    draw_board ();
    draw_fps (w_width - 100) (w_height - 20);

    draw_text
      (Format.sprintf "%d enitites" (World.size ()))
      5 (w_height - 20) 20 Color.white;

    (* Draw all sprites: *)
    begin
      let$ { angle; draw }, e = Sprite in
      draw ~angle e
    end;

    end_drawing ()
end

let fps = 30

let pipeline : (module SYSTEM) array =
  [|
    (module MouseSystem);
    (module WhackSystem);
    (module TweenSystem);
    (module RenderSystem);
  |]

let loop () =
  while not (window_should_close ()) do
    let dt = get_frame_time () in
    Array.iter (fun (module S : SYSTEM) -> S.update ~dt) pipeline
  done;
  close_window ()

let () =
  init_window w_width w_height "whac-a-ml";
  load_textures ();
  set_target_fps fps;
  loop ()
