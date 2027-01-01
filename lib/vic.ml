module Vic = struct

  (* TODO: Add type for the frame buffer Biggarray *)

  type chip =
  {
    phy2: bool
  ; ba: bool
  ; aec: bool
  ; irq: bool
  ; csb: bool (* chip select cs/*)
  ; rw: bool (* r/w  *)
  ; data: int (* data bus *)
}

end
