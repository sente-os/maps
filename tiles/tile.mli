(** A vector tile, in Mapbox's format and OpenMapTiles' schema. *)

type kind = Point | Line | Area

type feature = {
  id : int;  (** [0] where it has none. *)
  kind : kind;
  tags : (string * string) list;
  parts : float array list;
      (** Each an [x] then a [y], in widths of the tile from its top left. *)
}

type t
type error = [ `Damaged ]

val of_string : string -> (t, [> error ]) result
val features : t -> string -> feature list

val tag : string -> feature -> string
(** [""] where it has none. *)
