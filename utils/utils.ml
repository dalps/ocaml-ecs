module O = struct
  include Option

  let ( <|> ) a b = match a with Some x -> Some x | None -> b ()
  let ( <$> ) = map
end

module L = struct
  include List
end

let ( >> ) f g x = g (f x)
let ( !! ) = O.get
let pr = Format.printf
let spr = Format.asprintf
let pf = Format.fprintf

let log ?(src : string option) ?(debug = true) s =
  Format.kasprintf
    (fun s ->
      if debug then
        match src with
        | None -> pr "%s\n%!" s
        | Some src -> pr "[%s] %s\n%!" src s)
    s
