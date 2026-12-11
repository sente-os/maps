(** A view being drawn: shapes over those before them, and names that do not
    cross. *)

module Drawing = Guitype.Drawing
module Tile = Tiles.Tile
module Camera = Tiles.Camera

type t

val make :
  camera:Camera.t ->
  width:float ->
  height:float ->
  (Camera.address * Tile.t) list ->
  t

val shapes : t -> unit Drawing.t list
val fill : t -> int -> unit

val area : t -> ?edge:int -> string -> int -> (Tile.feature -> bool) -> unit
(** [area t layer color picked]; a color is [0xrrggbb]. *)

val line :
  t ->
  ?dash:float ->
  string ->
  int ->
  width:float ->
  (Tile.feature -> bool) ->
  unit

type face = { size : float; bold : bool; italic : bool; ink : int; paper : int }

val points : t -> string -> (Tile.feature * Drawing.point) list
(** Of a layer, those the view shows. *)

val paths : t -> string -> (Tile.feature * Drawing.point array) list

val once : t -> string -> Drawing.point -> far:float -> bool
(** Whether a name is not yet near there, and it is from now on. *)

val again : t -> string -> unit
(** That the last [once] of a name was not placed after all. *)

val name :
  t -> face -> ?pad:float -> ?dot:int -> Drawing.point -> string -> bool
(** Whether there was room. With a [dot], it is under it. *)

val along : t -> face -> Drawing.point array -> string -> bool
