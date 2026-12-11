(** {{:https://photon.komoot.io} Photon}, which finds places in OpenStreetMap.
*)

type error = [ `Unreadable ]

val search : latitude:float -> longitude:float -> string -> string
(** The address of what a text finds, those near there first. *)

val nearest : latitude:float -> longitude:float -> string

val read : string -> (Place.t list, [> error ]) result
(** What an address answers. *)
