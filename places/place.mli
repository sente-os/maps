type t = {
  name : string;
  kind : string;  (** [Museum], or [""]. *)
  where : string;
  latitude : float;
  longitude : float;
  across : (float * float) option;  (** Its west and its east. *)
  osm : string;
      (** Its element in OpenStreetMap, [node/123], or [""]. See {!Osm}. *)
}

val same : t -> t -> bool

val called : string -> t -> bool
(** Whether its name holds a text, in any case. *)

val coordinates : t -> string

val away : latitude:float -> longitude:float -> t -> string
(** How far it is from there, [1.2 km]. *)

val to_text : t -> string

val of_text : string -> t option
(** [to_text] undone. *)
