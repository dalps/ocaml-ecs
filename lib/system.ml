module type SYSTEM = sig
  val query : dt:int -> unit
  val update : dt:int -> unit
end

module Make (S : SYSTEM) = struct

end
