(** Maps' window: the map, and the panel over it that finds places. *)

type outside = {
  download :
    ?timeout:Mtime.Span.t ->
    url:string ->
    string ->
    (Guitype_web.outcome, Guitype_web.error) result;
      (** Fetches the address into the file, as {!Guitype_web.download} does. *)
  open_url : string -> (unit, Guitype.Program.error) result;
      (** Opens a link in the program that does. *)
  copy : string -> unit;  (** Puts the text on the clipboard. *)
}
(** What the window reaches outside the program. *)

val make :
  sw:Eio.Switch.t ->
  domains:_ Eio.Domain_manager.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  outside:outside ->
  settings:string ->
  cache:string ->
  icon:string ->
  language:string ->
  unit ->
  unit
(** Opens the window. The place it was left at, the places looked up and the
    favorites go in a folder of Maps' in [settings], and the tiles in one in
    [cache]. [icon] is the file whose icon the search shows, Maps' own. Places
    are named in [language], ISO 639's, where the map has it.

    @raise Invalid_argument outside {!Guitype.App.run}. *)
