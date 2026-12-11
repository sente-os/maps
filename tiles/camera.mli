(** Where a map is looked at from, in Web Mercator. *)

type t = {
  x : float;
  y : float;  (** The middle, in widths of the world from its top left. *)
  zoom : float;
}

type address = { z : int; column : int; row : int }

module Addresses : Hashtbl.S with type key = address

val compare_address : address -> address -> int
val at : latitude:float -> longitude:float -> zoom:float -> t
val longitude : t -> float
val latitude : t -> float

val world : t -> float
(** How wide the world is, in points. *)

val point :
  t -> width:float -> height:float -> x:float -> y:float -> float * float
(** Where a place of the world is in a view. *)

val place :
  t -> width:float -> height:float -> x:float -> y:float -> float * float
(** The place of the world at a point of a view: [point] undone. *)

val pan : t -> x:float -> y:float -> t
(** As dragged by so many points. *)

val zoom_at :
  t -> width:float -> height:float -> x:float -> y:float -> float -> t
(** Zoomed to a level, what is at a point of the view staying there. *)

val least : float
val most : float

val tiles : t -> width:float -> height:float -> address list
(** The tiles a view shows, those nearest its middle first. *)

val parent : address -> address option
