open Utils
open Component

type 'a t = 'a query = ..

type _ t +=
  | Seq : 'a t * 'b t -> ('a * 'b) t
  | Alt : 'a t * 'b t -> ('a, 'b) Either.t t
  | Com : 'a Component.t -> 'a t

let ( & ) q1 q2 = Seq (q1, q2)
let ( * ) q1 q2 = Seq (q1, q2)
let ( / ) q1 q2 = Alt (q1, q2)
let ( ~! ) c = Com c

let rec pp : type a. Format.formatter -> a t -> unit =
 fun out -> function
  | Seq (q, p) -> pf out "%a & %a" pp q pp p
  | Alt (q, p) -> pf out "%a / %a" pp q pp p
  | Com c -> pf out "(module _)"
  | c -> pf out "%a" Xconstr.pp (Xconstr.of_val c)

(** [run q t] runs the component query [q] of type ['a query] on an association
    table [t] and returns some data of type ['a] if [t] binds the combination of
    components indicated by [q], [None] otherwise. *)
let rec run : type a. a t -> Table.t -> a option =
 fun q e ->
  let open O in
  match q with
  | Seq (p, r) ->
      begin match run p e with
      | None -> None
      | Some v1 -> (
          match run r e with Some v2 -> Some (v1, v2) | None -> None)
      end
  | Alt (p, r) -> Either.left <$> run p e <|> fun () -> Either.right <$> run r e
  | Com q -> Table.find q e
  | c -> Table.find_constr c e
