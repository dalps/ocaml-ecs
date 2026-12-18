module O = CCOption
module L = CCList

let ( >> ) f g x = g (f x)
let ( !! ) = O.get
