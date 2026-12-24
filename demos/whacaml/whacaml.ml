open Ecs
open Raylib
module Ray = Raylib
module World = World.Make ()
open World
module O = CCOption
module V2 = Ray.Vector2

type position = Raylib.Vector2.t
and mole = unit
and hammer = unit
and sprite = { angle : float; draw : angle:float -> Entity.t -> unit }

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
let mole_interval = 1.
let bonk_radius = 10.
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

let draw_hammer ~angle e =
  let^ v = Entity.get Position e in
  draw_circle_v v 20. Color.red
(* draw_rectangle_pro
    (Rectangle.create (V2.x v) (V2.y v) 10. 20.)
    v angle Color.red *)

let draw_mole ~angle e =
  let^ v = Entity.get Position e in
  draw_ellipse_v v 10. 20. Color.blue

let hammer =
  let e = spawn ~name:"hammer" () in
  Entity.add (module Position) (V2.zero ()) e;
  Entity.add (module Hammer) () e;
  Entity.add (module Sprite) (make_sprite draw_hammer) e;
  e

let ( && ) (t : tween) t' = { t with next = Some t' }

let mole_spawner =
  let e = spawn ~name:"mole_spawner" () in
  let spawn _ =
    let m = World.spawn () in
    let x = CCFloat.random_range 20. (w_width_f -. 20.) st in
    let y = CCFloat.random_range 20. (w_height_f -. 20.) st in
    Entity.add (module Position) (V2.create x y) m;
    Entity.add (module Sprite) (make_sprite draw_mole) m;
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
    Entity.add (module Mole) () m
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
      match t.next with
      | Some t' ->
          (* t'.remaining <- t.duration; *)
          Entity.add (module Tween) t' e
      | None -> Entity.remove (module Tween) e
    end
    else
      let stage = 1. - (t.remaining / t.duration) in
      apply_opt2 t.on_update e stage
end

module WhackSystem : SYSTEM = struct
  open World
  open CCFloat

  let update ~dt =
    if is_mouse_button_pressed MouseButton.Left then
      (* Look for a mole that's within a small radius from the hammer and kill it *)
      let^ hammer_pos = Entity.get Position hammer in
      let$ (_, mole_pos), mole = Query.(Mole & Position) in

      if V2.distance hammer_pos mole_pos < bonk_radius then begin
        Entity.add (module Tween) (make_tween ~on_end:kill 0.5) mole
      end
end

module MouseSystem : SYSTEM = struct
  open World

  let update ~dt =
    let$ (_, v), h = Query.(Hammer & Position) in
    let mv = get_mouse_position () in
    V2.(set_x v (x mv));
    V2.(set_y v (y mv))
end

module RenderSystem : SYSTEM = struct
  open World

  let update ~dt =
    begin_drawing ();
    draw_fps (w_width - 100) (w_height - 20);

    draw_text
      (Format.sprintf "%d enitites" (World.size ()))
      5 (w_height - 20) 20 Color.blue;

    clear_background Color.white;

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
  set_target_fps fps;
  loop ()
