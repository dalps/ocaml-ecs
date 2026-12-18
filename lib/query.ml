open Utils

type 'a query = ..

type 'a query +=
  | Seq : 'a query * 'b query -> ('a * 'b) query
  | Alt : 'a query * 'b query -> ('a, 'b) Either.t query

let ( & ) q1 q2 = Seq (q1, q2)
let ( / ) q1 q2 = Alt (q1, q2)

let rec pp : type a. Format.formatter -> a query -> unit = fun out -> function
  | Seq (q, p) -> pf out "%a & %a" pp q pp p
  | Alt (q, p) -> pf out "%a / %a" pp q pp p
  | q -> pf out "."
