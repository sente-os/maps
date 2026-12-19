(** A vector tile, made for a test and read as one from the map's server. *)

type feature

val point : ?id:int -> (string * string) list -> float * float -> feature
(** Something of those tags at a place, each 0 to 1 across and down the tile. *)

val line : (string * string) list -> (float * float) list -> feature

val area : (string * string) list -> (float * float) list list -> feature
(** The first corners round it; those that go round the other way are a hole. *)

val to_string : (string * feature list) list -> string
(** The tile of the layers, each with its name, as a server sends it. *)

val make : (string * feature list) list -> Tiles.Tile.t
