(* What Maps keeps between its runs: the place it was left at, the places
   looked up and the favorites, in its settings, and tiles, in its cache. *)

module Files = Guitype.Files
module Camera = Tiles.Camera
module Place = Places.Place

(* What OpenFreeMap answers of its tiles, as far as it is read here. *)
type planet = { tiles : string list } [@@deriving wiretype]

type t = {
  web : Guitype_web.t;
  settings : string;
  favorites : string;
  cache : string;
  tiles : string;
}

let folder path =
  (match Sys.mkdir path 0o755 with () -> () | exception Sys_error _ -> ());
  path

let make web =
  let within parent name = folder (Filename.concat parent name) in
  let settings = within (Files.folder Settings) "Maps" in
  let cache = within (Files.folder Cache) "Maps" in
  {
    web;
    settings;
    favorites = within settings "Favorites";
    cache;
    tiles = within cache "tiles";
  }

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Some text
  | exception Sys_error _ -> None

let write path text =
  match
    Out_channel.with_open_bin path (fun file ->
        Out_channel.output_string file text)
  with
  | () -> ()
  | exception Sys_error why ->
      Source.L.warn (fun m -> m "a file was not written: %s" why)

let remove path =
  match Sys.remove path with () -> () | exception Sys_error _ -> ()

let files folder =
  match Sys.readdir folder with
  | names -> List.map (Filename.concat folder) (Array.to_list names)
  | exception Sys_error _ -> []

(* The place it was left at. *)

let view_file t = Filename.concat t.settings "view"

let view t =
  Option.bind
    (read (view_file t))
    (fun text ->
      match
        List.map Float.of_string_opt
          (String.split_on_char ' ' (String.trim text))
      with
      | Some x :: Some y :: Some zoom :: _
        when x >= 0. && x <= 1. && y >= 0. && y <= 1. && zoom >= Camera.least
             && zoom <= Camera.most ->
          Some ({ x; y; zoom } : Camera.t)
      | _ -> None)

let keep_view t ({ x; y; zoom } : Camera.t) =
  write (view_file t) (Printf.sprintf "%.8f %.8f %.3f\n" x y zoom)

(* Places, each four lines. *)

let recent_file t = Filename.concat t.settings "recent"

let recent t =
  let rec places = function
    | a :: b :: c :: d :: rest ->
        List.filter_map Place.of_text [ String.concat "\n" [ a; b; c; d ] ]
        @ places rest
    | _ -> []
  in
  match read (recent_file t) with
  | Some text -> places (String.split_on_char '\n' text)
  | None -> []

let most_recent = 20

let remember t place =
  let others = List.filter (fun p -> not (Place.same place p)) (recent t) in
  let places = List.filteri (fun i _ -> i < most_recent) (place :: others) in
  write (recent_file t) (String.concat "" (List.map Place.to_text places));
  places

let kept_favorites t =
  List.filter_map
    (fun path ->
      Option.map
        (fun place -> (path, place))
        (Option.bind (read path) Place.of_text))
    (files t.favorites)

let favorites t =
  let name (p : Place.t) = String.lowercase_ascii p.name in
  List.sort
    (fun a b -> String.compare (name a) (name b))
    (List.map snd (kept_favorites t))

let forget_favorite t place =
  List.iter
    (fun (path, p) -> if Place.same p place then remove path)
    (kept_favorites t)

(* A file named as the place is. *)
let add_favorite t (place : Place.t) =
  let name = String.map (function '/' -> '-' | c -> c) place.name in
  let name = if String.starts_with ~prefix:"." name then "-" ^ name else name in
  let rec free i =
    let path =
      Filename.concat t.favorites
        (if i = 1 then name else Printf.sprintf "%s %d" name i)
    in
    if Sys.file_exists path then free (i + 1) else path
  in
  forget_favorite t place;
  write (free 1) (Place.to_text place)

(* Tiles. *)

let tile_file t ({ z; column; row } : Camera.address) =
  Filename.concat t.tiles (Printf.sprintf "%d-%d-%d.pbf" z column row)

let fetch t ~url path =
  match Guitype_web.download t.web ~url path with
  | Ok Fetched -> Ok ()
  | Ok Not_found ->
      write path "";
      Ok ()
  | Error (`Download _ as e) -> Error (Guitype_web.error_to_string e)

(* Where the tiles are: it changes with each new copy of the world. *)
let tiles_address t =
  let path = Filename.concat t.cache "planet.json" in
  (* Not reached, the one it gave last time may do. *)
  (match fetch t ~url:"https://tiles.openfreemap.org/planet" path with
  | Ok () | Error (_ : string) -> ());
  match Option.map (Wiretype.Json.decode planet_shape) (read path) with
  | Some (Ok { tiles = address :: _ })
    when String.starts_with ~prefix:"https://tiles.openfreemap.org/" address ->
      Some address
  | Some (Ok _ | Error (_ : Wiretype.Problem.t list)) | None -> None

let tile_url address ({ z; column; row } : Camera.address) =
  let holes = [ ("{z}", z); ("{x}", column); ("{y}", row) ] in
  List.fold_left
    (fun address (hole, n) ->
      match String.index_opt address '{' with
      | Some at
        when at + 3 <= String.length address
             && String.equal (String.sub address at 3) hole ->
          String.sub address 0 at ^ Int.to_string n
          ^ String.sub address (at + 3) (String.length address - at - 3)
      | Some _ | None -> address)
    address holes

(* The cache's, in bytes. *)
let most_kept = 200_000_000

let prune t =
  let files =
    List.filter_map
      (fun path ->
        match Unix.stat path with
        | { Unix.st_mtime; st_size; _ } -> Some (path, st_mtime, st_size)
        | exception Unix.Unix_error _ -> None)
      (files t.tiles)
  in
  let newest = List.sort (fun (_, a, _) (_, b, _) -> Float.compare b a) files in
  let (_ : int) =
    List.fold_left
      (fun kept (path, _, size) ->
        if kept + size > most_kept then remove path;
        kept + size)
      0 newest
  in
  ()

(* As seen now, so that it is among the last to go. *)
let touch path =
  match Unix.utimes path 0. 0. with
  | () -> ()
  | exception Unix.Unix_error _ -> ()

let answers = Atomic.make 0
let fresh () = Atomic.fetch_and_add answers 1

(* An answer from the web, as text. *)
let ask t url =
  let path = Filename.concat t.cache (Printf.sprintf "answer-%d" (fresh ())) in
  Fun.protect
    ~finally:(fun () -> remove path)
    (fun () ->
      match
        Guitype_web.download t.web ~timeout:Mtime.Span.(10 * s) ~url path
      with
      | Ok Fetched -> read path
      | Ok Not_found | Error (`Download _) -> None)
