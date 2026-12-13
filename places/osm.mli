(** {{:https://www.openstreetmap.org} OpenStreetMap}'s own record of a place:
    what its mappers wrote of it. *)

type details = {
  address : string;  (** [25 Old Broad Street, London EC2N 1HQ], or [""]. *)
  hours : string list;
      (** As it gives them, [Mo-Fr 08:00-18:00], a rule a line. *)
  phone : string;
  website : string;
  email : string;
  facts : string list;  (** [Italian, pizza], [Wheelchair access], [Wi-Fi]. *)
  description : string;
}

type error = [ `Unreadable ]

val address : string -> string
(** Where an element is asked for: [node/123]'s. *)

val of_id : int -> string
(** An element as OpenMapTiles' tiles number it, ten times its id and one for a
    node, two for a way and three for a relation; [""] if not one. *)

val read : string -> (details, [> error ]) result
(** What the address answers. *)

val is_empty : details -> bool
