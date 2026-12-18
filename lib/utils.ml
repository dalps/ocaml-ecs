module O = CCOption
module L = CCList

let ( >> ) f g x = g (f x)
let ( !! ) = O.get
let pr = Format.printf
let spr = Format.asprintf
let pf = Format.fprintf
let log s = Format.kasprintf (pr "%s\n") s
