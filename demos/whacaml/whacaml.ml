open Ecs
open Raylib
module Ray = Raylib
module World = World.Make ()
open World
module O = CCOption

type position = Raylib.Vector2.t
and caml = unit
and drom = unit
and mallet = unit
and target = unit
and holed = int * int

and sprite = {
  mutable angle : float;
  (* mutable scale : float; *)
  mutable transparency : float;
  z_index : int;
  draw : sprite -> Entity.t -> unit;
}

and tween = {
  duration : float;
  mutable remaining : float;
  on_update : (Entity.t -> float -> unit) option;
  on_end : (Entity.t -> unit) option;
  next : tween option;
}
[@@deriving component]

module V2 = struct
  include Ray.Vector2

  let set v mv =
    set_x v (x mv);
    set_y v (y mv)

  let copy v = scale v 1.
end

let spr = Format.sprintf
let debug = false
let w_width = 800
let w_height = 500
let w_width_f = float_of_int w_width
let w_height_f = float_of_int w_height
let st = Random.get_state ()
let mole_interval = 0.4
let bonk_radius = 50.
let bonk_offset = V2.create bonk_radius 0.
(* Added to cursor's position to make the strike happen closer to the mallet's head. *)

let dummy_texture =
  Texture2D.create
    (TextureId.of_uint Unsigned.UInt.zero)
    0 0 0 PixelFormat.Compressed_astc_4x4_rgba

let caml_texture = ref dummy_texture
let drom_texture = ref dummy_texture
let mallet_texture = ref dummy_texture
let burrow_texture = ref dummy_texture
let hole_texture = ref dummy_texture
let star_texture = ref dummy_texture
let ( !! ) o = O.get !o

let load_textures () =
  caml_texture := load_texture "./demos/whacaml/assets/google_noto_camel_2.png";
  drom_texture := load_texture "./demos/whacaml/assets/google_noto_camel_1.png";
  mallet_texture := load_texture "./demos/whacaml/assets/mallet.png";
  burrow_texture := load_texture "./demos/whacaml/assets/burrow.png";
  hole_texture := load_texture "./demos/whacaml/assets/hole.png";
  star_texture := load_texture "./demos/whacaml/assets/star.png"

module Sfx = struct
  let swing = ref None
  let spawn = ref None
  let error = ref None
  let score = ref None
  let bonk = ref None

  let load_sounds () =
    swing := O.some @@ load_sound "./demos/whacaml/assets/fum.wav";
    spawn := O.some @@ load_sound "./demos/whacaml/assets/rise.wav";
    error := O.some @@ load_sound "./demos/whacaml/assets/error.wav";
    score := O.some @@ load_sound "./demos/whacaml/assets/drom.wav";
    bonk := O.some @@ load_sound "./demos/whacaml/assets/bonk.wav"
end

let make_sprite ?(z_index = 999) ?(transparency = 1.) ?(angle = 0.) draw :
    sprite =
  { z_index; angle; transparency; draw }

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

let hole_rx = 55.
let hole_ry = 20.
let board_rect = Rectangle.create 0. 0. w_width_f w_height_f
let board_subx = 4
let board_suby = 3
let dunes = grid_of_rect board_subx board_suby board_rect
let deg2rad = Float.pi /. 180.
let fact = 0.20

let make_rectangle v1 v2 =
  let open V2 in
  Rectangle.create (x v1) (y v1) (x v2) (y v2)

let get_texture_dims texture =
  (Texture.width texture |> float_of_int, Texture.height texture |> float_of_int)

let get_texture_center ?(factor = fact) texture v =
  let size_x, size_y = get_texture_dims !texture in
  let s = V2.(scale (create size_x size_y) factor) in
  V2.(subtract v (scale s 0.5))

let draw_background () = draw_rectangle_rec board_rect Color.brown

let setup_dunes () =
  let factor = 0.4 in
  let draw_hole _ e =
    let^ v = Entity.get Position e in
    let v = get_texture_center ~factor burrow_texture v in
    draw_texture_ex !hole_texture v 0. factor Color.white
  in
  let draw_dune _ e =
    let^ v = Entity.get Position e in
    let v = get_texture_center ~factor burrow_texture v in
    draw_texture_ex !burrow_texture v 0. factor Color.white
  in
  Array.iter
    (Array.iter (fun v ->
         let e = World.spawn () in
         Entity.add (module Position) v e;
         Entity.add (module Sprite) (make_sprite ~z_index:1 draw_hole) e;

         let e = World.spawn () in
         Entity.add (module Position) v e;
         Entity.add (module Sprite) (make_sprite ~z_index:3 draw_dune) e))
    dunes

let draw_rotated_texture ?(color = Color.white) ?(scale_factor = fact)
    ?(origin_offset = V2.(zero ())) texture angle v =
  let size_x, size_y = get_texture_dims !texture in
  let src_rec = Rectangle.create 0. 0. size_x size_y in
  let s = V2.(scale (create size_x size_y) scale_factor) in
  let dst_rec = make_rectangle v s in
  let origin = V2.(scale s 0.5 |> add origin_offset) in
  draw_texture_pro !texture src_rec dst_rec origin angle color

let draw_mallet self e =
  let^ v = Entity.get Position e in
  draw_rotated_texture
    ~origin_offset:V2.(create 20. 20.)
    mallet_texture self.angle v;
  if debug then begin
    (* draw_circle_v v 5. Color.blue;
    draw_circle_lines_v v bonk_radius Color.blue; *)
    draw_circle_v (V2.add v bonk_offset) 5. Color.blue;
    draw_circle_lines_v (V2.add v bonk_offset) bonk_radius Color.blue
  end

let draw_caml self e =
  let^ v = Entity.get Position e in
  let v' = get_texture_center caml_texture v in
  draw_texture_ex !caml_texture v' 0. fact Color.white;
  if debug then begin
    draw_circle_v v 5. Color.blue;
    draw_circle_lines_v v bonk_radius Color.blue;
    draw_circle_v v' 5. Color.green
  end

let draw_drom self e =
  let^ v = Entity.get Position e in
  let v' = get_texture_center drom_texture v in
  draw_texture_ex !drom_texture v' 0. fact Color.beige;
  if debug then begin
    draw_circle_v v 5. Color.blue;
    draw_circle_lines_v v bonk_radius Color.blue;
    draw_circle_v v' 5. Color.green
  end

let with_alpha c alpha = Color.(create (r c) (g c) (b c) alpha)

let draw_star self e =
  let^ v = Entity.get Position e in
  draw_rotated_texture
    ~color:(with_alpha Color.white 217)
    star_texture self.angle ~scale_factor:0.05 v;
  if debug then begin
    draw_circle_v v 5. Color.blue
  end

let mallet =
  let e = spawn ~name:"mallet" () in
  Entity.add (module Position) (V2.zero ()) e;
  Entity.add (module Mallet) () e;
  Entity.add (module Sprite) (make_sprite ~z_index:997 draw_mallet) e;
  e

let ( && ) (t : tween) t' = { t with next = Some t' }

let emit_stars v =
  let d = Random.float 360. in
  distribute 0. 360. 4
  |> Array.iter @@ fun rot ->
     let m = World.spawn () in
     let vel = V2.(rotate (create 7.5 0.) ((rot +. d) *. deg2rad)) in
     let time = 0.2 in
     Entity.add (module Position) (V2.add vel v) m;
     Entity.add (module Sprite) (make_sprite ~angle:d draw_star) m;
     Entity.add
       (module Tween)
       (make_tween
          ~on_update:(fun e stage ->
            let^ s, v = Entity.get Query.(Sprite & Position) e in
            V2.set v (V2.add v vel))
          time
       && make_tween ~on_end:kill (1. -. time))
       m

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
        [] dunes
    in
    let hole, hole_v =
      List.nth free_holes (Random.int (List.length free_holes))
    in
    let start_v = V2.(add hole_v (create (-5.) 25.)) in
    let y = V2.y start_v in
    let ascent = 40. in
    let idle_time = 0.5 in
    let ascent_time = 0.2 in
    (* It has been assigned a hole *)
    Entity.add (module Holed) hole m;
    (* It can be hit *)
    Entity.add (module Target) () m;
    (* It has a position *)
    Entity.add (module Position) start_v m;
    play_sound !!Sfx.spawn;
    (* Animation + death *)
    Entity.add
      (module Tween)
      (make_tween
         ~on_update:(fun e stage ->
           let^ v = Entity.get Position e in
           V2.set_y v (lerp y (y -. ascent) stage))
         ascent_time
      && make_tween idle_time
      && make_tween
           ~on_update:(fun e stage ->
             let^ v = Entity.get Position e in
             V2.set_y v (lerp (y -. ascent) (y +. ascent) stage))
           ~on_end:kill ascent_time)
      m;
    (* Set the appearance and behavior randomly *)
    let n = Random.int 2 = 0 in
    Entity.add
      (module Sprite)
      (make_sprite ~z_index:2 (if n then draw_caml else draw_drom))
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

let score_ref = ref 0

let draw_text_v ?(color = Color.white) ?(size = 20.) text _ e =
  let^ v = Entity.get Position e in
  draw_text_ex (get_font_default ()) text v size 1. color

let score =
  let size = 32. in
  let draw self e = draw_text_v (spr "SCORE: %d" !score_ref) ~size self e in
  let e = World.spawn () in
  Entity.add
    (module Position)
    (V2.create ((w_width_f *. 0.5) -. (size *. 2.)) (w_height_f -. size))
    e;
  Entity.add (module Sprite) (make_sprite draw) e

let floating_score text v color =
  let e = World.spawn () in
  let size = 28. in
  Entity.add (module Position) V2.(subtract v (create (size *. 0.5) 0.)) e;
  Entity.add (module Sprite) (make_sprite (draw_text_v ~size ~color text)) e;
  let y = V2.y v in
  Entity.add
    (module Tween)
    (make_tween
       ~on_update:(fun e stage ->
         let^ v = Entity.get Position e in
         V2.set_y v (lerp y (y -. 20.) stage))
       0.5
    && make_tween 0.5 ~on_end:kill)
    e

module WhackSystem : SYSTEM = struct
  (** This system makes the mallet swing upon user clicks and eventually
      eliminates moles when the mallet is close enough. It features an instance
      of the [/] alternation query combinator. *)

  open World

  let update ~dt =
    if is_mouse_button_pressed MouseButton.Left then (
      let^ mallet_pos = Entity.get Position mallet in
      let$ (kind, (_, mole_pos)), mole =
        Query.((Caml / Drom) & Target & Position)
      in

      Entity.add (module Tween) swing_animation mallet;
      play_sound !!Sfx.swing;

      let head_pos = V2.add mallet_pos bonk_offset in
      if V2.(distance head_pos mole_pos < bonk_radius) then begin
        play_sound !!Sfx.bonk;
        Entity.add (module Tween) (make_tween ~on_end:kill 0.5) mole;
        (* Prevent taking further hits: *)
        Entity.remove (module Target) mole;

        let text_start_v = V2.(subtract mole_pos (create 0. 20.)) in
        match kind with
        | Either.Left _ ->
            decr score_ref;
            play_sound !!Sfx.error;
            floating_score (spr "-1") text_start_v Color.red
        | Either.Right _ ->
            incr score_ref;
            emit_stars mole_pos;
            play_sound !!Sfx.score;
            floating_score (spr "+1") text_start_v Color.yellow
      end)
end

module MouseSystem : SYSTEM = struct
  (** This system is responsible for making the mallet sprite follow the mouse
      cursor. *)

  open World

  let update ~dt =
    let$ (_, v), h = Query.(Mallet & Position) in
    let mv = get_mouse_position () in
    V2.set v mv
end

module RenderSystem : SYSTEM = struct
  (** This system draws every entity with a sprite component on the screen. The
      entities are drawn in the order induced by the z-index field to simulate
      depth. *)

  open World

  let update ~dt =
    begin_drawing ();
    clear_background Color.white;

    draw_background ();

    (* Draw all sprites, sorted by [z_index] *)
    World.fold (fun acc e s -> (s, e) :: acc) [] Sprite
    |> List.sort (fun ({ z_index = z1; _ }, _) ({ z_index = z2; _ }, _) ->
        Int.compare z1 z2)
    |> List.iter (fun (sprite, e) -> sprite.draw sprite e);

    if debug then begin
      draw_fps (w_width - 100) (w_height - 20)
    end;

    draw_text
      (spr "%d enitites" (World.size ()))
      5 (w_height - 20) 20 Color.white;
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
  init_audio_device ();
  Sfx.load_sounds ();
  load_textures ();
  set_target_fps fps;
  setup_dunes ();
  loop ()
