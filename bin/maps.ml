(* Maps: its window, on this computer. *)

open Guitype
module Store = Maps_screens.Store

let signature = "application/x-vnd.sente-maps"

(* Of the names of places, as the system's words are. *)
let language () =
  let of_ name =
    match Sys.getenv_opt name with
    | Some value when String.length value >= 2 ->
        Some (String.lowercase_ascii (String.sub value 0 2))
    | Some _ | None -> None
  in
  match List.find_map of_ [ "LC_MESSAGES"; "LANG" ] with
  | Some language when not (String.equal language "c.") -> language
  | Some _ | None -> "en"

(* Only a program that runs may install one. *)
let install_file_type () =
  match Store.install ~app:signature with
  | Ok () -> ()
  | Error why ->
      Maps_screens.Source.L.warn (fun m ->
          m "favorites have no file type: %s"
            (Guitype_haiku.error_to_string why))

let system_folder which =
  match Files.folder which with
  | Ok path -> path
  | Error e ->
      prerr_endline (Files.error_to_string e);
      exit 1

let () =
  Log.setup ();
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mono_clock = Eio.Stdenv.mono_clock env in
  let about =
    {
      App.name = "Maps";
      version = Version.number;
      description =
        "The world, from OpenStreetMap. A search is sent to photon.komoot.io.";
      maker = "Sente";
      since = 2026;
    }
  in
  let web =
    Guitype_web.create ~sw ~net:(Eio.Stdenv.net env) ~mono_clock ~about
  in
  let language = language () in
  App.main ~id:signature ~about (fun () ->
      install_file_type ();
      Maps_screens.Viewer.make ~sw
        ~domains:(Eio.Stdenv.domain_mgr env)
        ~mono_clock
        ~outside:
          {
            download =
              (fun ?timeout ~url path ->
                Guitype_web.download web ?timeout ~url path);
            open_url = Program.open_url;
            copy = Clipboard.copy;
          }
        ~settings:(system_folder Settings) ~cache:(system_folder Cache)
        ~icon:(Unix.realpath Sys.executable_name)
        ~language ())
