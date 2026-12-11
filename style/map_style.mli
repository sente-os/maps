val draw :
  language:string ->
  camera:Tiles.Camera.t ->
  width:float ->
  height:float ->
  (Tiles.Camera.address * Tiles.Tile.t) list ->
  unit Guitype.Drawing.t list
(** The map, as a view of that size shows it. [language] is ISO 639's, [en]. *)
