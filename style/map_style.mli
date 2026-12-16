type spot = {
  name : string;
  kind : string;  (** As a person says it: [Station], [Art gallery]. *)
  id : int;
      (** A point of interest's, as OpenMapTiles number them; [0] for any other.
      *)
  at : Guitype.Drawing.point;
  box : Guitype.Drawing.rect;  (** Round the name, where it is written. *)
}
(** A name written on the map, of a place a click can choose. *)

val draw :
  language:string ->
  camera:Tiles.Camera.t ->
  width:float ->
  height:float ->
  (Tiles.Camera.address * Tiles.Tile.t) list ->
  unit Guitype.Drawing.t list * spot list
(** The map, as a view of that size shows it, and the places it names.
    [language] is ISO 639's, [en]. *)
