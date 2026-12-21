(* Maps' window on a web that is not there, used as a person would. *)

module Headless = Guitype.Headless
module Viewer = Maps_screens.Viewer
module Place = Places.Place

type reply =
  | Answer of string
  | Missing
  | Unreachable
  | Later of reply Eio.Promise.t

type maps = {
  screen : Headless.t;
  pass : int -> unit;  (** Lets so many milliseconds go by. *)
  until : string -> (unit -> bool) -> unit;
      (** Waits for what is worked out on a thread of its own. *)
  web : (string -> reply) ref;  (** What the web says of an address. *)
  asked : string list ref;  (** The addresses asked for, newest first. *)
  opened : string list ref;  (** The links opened, newest first. *)
  copied : string list ref;
  folder : string;
}

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

let in_folder f =
  let folder = Filename.temp_dir "maps" "screens" in
  Fun.protect ~finally:(fun () -> remove folder) (fun () -> f folder)

let write path text =
  Out_channel.with_open_bin path (fun file ->
      Out_channel.output_string file text)

let frame = 16

(* A run of Maps: what it keeps is in the folder, for the next to find. *)
let run ?(web = fun _ -> Unreachable) folder f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio_mock.Clock.Mono.make () in
  let web = ref web in
  let asked = ref [] and opened = ref [] and copied = ref [] in
  let download ?timeout:_ ~url path =
    asked := url :: !asked;
    let rec take = function
      | Answer text ->
          write path text;
          Ok Guitype_web.Fetched
      | Missing -> Ok Guitype_web.Not_found
      | Unreachable -> Error (`Download "there is no web in a test")
      | Later reply -> take (Eio.Promise.await reply)
    in
    take (!web url)
  in
  let outside : Viewer.outside =
    {
      download;
      open_url =
        (fun link ->
          opened := link :: !opened;
          Ok ());
      copy = (fun text -> copied := text :: !copied);
    }
  in
  Headless.run
    (Viewer.make ~sw
       ~domains:(Eio_mock.Domain_manager.create ())
       ~mono_clock:clock ~outside ~settings:folder ~cache:folder ~icon:"Maps"
       ~language:"en")
    (fun screen ->
      let pass ms =
        for _ = 1 to (ms + frame - 1) / frame do
          let now = Eio.Time.Mono.now clock in
          Option.iter
            (Eio_mock.Clock.Mono.set_time clock)
            (Mtime.add_span now Mtime.Span.(frame * ms));
          Headless.settle screen
        done
      in
      let rec until ?(tries = 2000) what is_so =
        Headless.settle screen;
        if not (is_so ()) then
          if tries = 0 then
            Alcotest.failf "not %s:\n%s" what (Headless.screen screen)
          else (
            Eio.Time.Mono.sleep_span env#mono_clock Mtime.Span.(1 * ms);
            until ~tries:(tries - 1) what is_so)
      in
      f
        {
          screen;
          pass;
          until = (fun what is_so -> until what is_so);
          web;
          asked;
          opened;
          copied;
          folder;
        })

let test ?web name f =
  Alcotest.test_case name `Quick (fun () ->
      in_folder @@ fun folder -> run ?web folder f)

let holds text part =
  let long = String.length part in
  let rec at i =
    i + long <= String.length text
    && (String.equal (String.sub text i long) part || at (i + 1))
  in
  at 0

let has t text = holds (Headless.screen t.screen) text

let shows t text =
  if not (has t text) then
    Alcotest.failf "%S is not in:\n%s" text (Headless.screen t.screen)

let hides t text =
  if has t text then
    Alcotest.failf "%S is in:\n%s" text (Headless.screen t.screen)

let press t = Headless.press t.screen
let shortcut t = Headless.shortcut t.screen
let point t what (x, y) = Headless.point_at t.screen what ~x ~y

let click t at =
  point t Pressed at;
  point t Released at

let type_ t text = Headless.edit t.screen text

(* Types, and waits out the pause a search waits for. *)
let search t text =
  type_ t text;
  t.pass 400

let asked_of t part =
  List.filter (fun url -> holds url part) (List.rev !(t.asked))

let check_texts = Alcotest.(check (list string))

(* The middle of the map, as Copy location says it while no place is chosen. *)
let middle t =
  press t "Copy location";
  let said = match !(t.copied) with [] -> "" | text :: _ -> text in
  match
    List.map
      (fun part -> Float.of_string_opt (String.trim part))
      (String.split_on_char ',' said)
  with
  | [ Some latitude; Some longitude ] -> (latitude, longitude)
  | _ -> Alcotest.fail "no location was copied"

let view_file folder = List.fold_left Filename.concat folder [ "Maps"; "view" ]

(* Where it is left at, as it is quit. *)
let left_at t =
  Headless.close t.screen "Maps";
  let text =
    In_channel.with_open_bin (view_file t.folder) In_channel.input_all
  in
  match
    List.map Float.of_string_opt (String.split_on_char ' ' (String.trim text))
  with
  | [ Some x; Some y; Some zoom ] -> ({ x; y; zoom } : Tiles.Camera.t)
  | _ -> Alcotest.failf "left at %S" text

let start_at folder ({ x; y; zoom } : Tiles.Camera.t) =
  Sys.mkdir (Filename.concat folder "Maps") 0o755;
  write (view_file folder) (Printf.sprintf "%.8f %.8f %.3f\n" x y zoom)

let near what = Alcotest.(check (float 0.01)) what

(* What Photon answers. *)

let found ?(kind = "attraction") ?(city = "London") ?(osm = 5) name
    (longitude, latitude) =
  Printf.sprintf
    {|{"geometry":{"coordinates":[%f,%f]},
       "properties":{"name":"%s","city":"%s","osm_value":"%s",
                     "osm_type":"W","osm_id":%d}}|}
    longitude latitude name city kind osm

let answer features =
  Answer (Printf.sprintf {|{"features":[%s]}|} (String.concat "," features))

let bridge = found "Tower Bridge" (-0.0754, 51.5055)
let tower = found "Tower of London" (-0.0761, 51.5081)
let is_search url = holds url "photon.komoot.io/api/"
let is_nearest url = holds url "photon.komoot.io/reverse"
let is_element url = holds url "api.openstreetmap.org"
let finds places url = if is_search url then answer places else Unreachable

let opens =
  test "it opens on the world, with nothing found" (fun t ->
      shows t {|window "Maps"|};
      shows t {|query ""|};
      shows t "Data from OpenStreetMap";
      shows t {|item "Favorite" disabled|};
      let latitude, longitude = middle t in
      near "latitude" 44.93 latitude;
      near "longitude" 10.8 longitude;
      press t "Find a place";
      hides t "Recent";
      check_texts "nothing was searched" [] (asked_of t "photon"))

let searches =
  test "a place is searched once the typing pauses"
    ~web:(finds [ bridge; tower ])
    (fun t ->
      type_ t "tow";
      shows t "Searching…";
      t.pass 200;
      type_ t "tower b";
      t.pass 200;
      check_texts "not yet" [] (asked_of t "photon");
      t.pass 200;
      check_texts "once, and near here"
        [
          "https://photon.komoot.io/api/?q=tower%20b&limit=12&lat=44.93&lon=10.80";
        ]
        (asked_of t "photon");
      hides t "Searching…";
      shows t "Tower Bridge";
      shows t "Attraction · London";
      shows t "Tower of London")

let chooses =
  test "a result chosen is shown on the map and remembered"
    ~web:(finds [ bridge; tower ])
    (fun t ->
      search t "tower";
      press t "Tower of London";
      shows t {|query "Tower of London"|};
      shows t "51.50810, -0.07610";
      hides t "Tower Bridge";
      let near what = Alcotest.(check (float 0.0001)) what in
      let ({ Tiles.Camera.zoom; _ } as left) = left_at t in
      near "close by" 16. zoom;
      near "latitude" 51.5081 (Tiles.Camera.latitude left);
      near "longitude, beside the panel" (-0.07798)
        (Tiles.Camera.longitude left);
      press t "Find a place";
      shows t "Recent";
      shows t "Tower of London")

let chooses_by_key =
  test "a result is chosen with the keys"
    ~web:(finds [ bridge; tower ])
    (fun t ->
      search t "tower";
      Headless.key t.screen Down;
      Headless.key t.screen Enter;
      shows t "51.50810, -0.07610";
      search t "bridge";
      Headless.key t.screen Enter;
      shows t "51.50550, -0.07540")

let finds_nothing =
  test "a search says it found nothing, or failed" ~web:(finds []) (fun t ->
      search t "xyzzy";
      shows t "No results";
      (t.web := fun _ -> Unreachable);
      search t "tower";
      hides t "No results";
      shows t "The search could not be reached";
      (t.web := fun _ -> Answer "<html>");
      search t "tower b";
      shows t "The search could not be reached";
      t.web := finds [ bridge ];
      search t "tower br";
      hides t "The search could not be reached";
      shows t "Tower Bridge")

let too_short =
  test "a letter is not a search" ~web:(finds [ bridge ]) (fun t ->
      search t " t ";
      check_texts "one letter" [] (asked_of t "photon");
      hides t "Searching…";
      search t "to";
      shows t "Tower Bridge";
      search t "";
      hides t "Tower Bridge")

let answers_late =
  test "an answer that comes late is not shown" (fun t ->
      let first, answer_first = Eio.Promise.create () in
      (t.web :=
         fun url ->
           if holds url "q=par&" then Later first else finds [ bridge ] url);
      search t "par";
      search t "tower";
      shows t "Tower Bridge";
      Eio.Promise.resolve answer_first (answer [ found "Paris" (2.35, 48.85) ]);
      Headless.settle t.screen;
      hides t "Paris";
      shows t "Tower Bridge")

let site =
  {|{"elements":[{"tags":{"addr:housenumber":"9","addr:street":"High Street",
     "opening_hours":"Mo-Fr 09:00-17:00","phone":"+44 20 0000",
     "website":"https://www.example.org/","wheelchair":"yes"}}]}|}

let details =
  test "what is known of a place is on its card" (fun t ->
      (t.web :=
         fun url -> if is_element url then Answer site else finds [ bridge ] url);
      search t "tower";
      press t "Tower Bridge";
      List.iter (shows t)
        [
          "9 High Street";
          "Mo-Fr 09:00-17:00";
          "+44 20 0000";
          "Wheelchair access";
        ];
      press t "example.org";
      check_texts "its site is opened"
        [ "https://www.example.org/" ]
        !(t.opened);
      press t "Copy name, address and coordinates";
      check_texts "copied"
        [ "Tower Bridge\nLondon\n51.50550, -0.07540" ]
        !(t.copied);
      shows t "(Copied)";
      t.pass 1600;
      hides t "(Copied)";
      check_texts "asked once"
        [ "https://api.openstreetmap.org/api/0.6/way/5.json" ]
        (asked_of t "openstreetmap"))

let escapes =
  test "Escape closes the list, then the place"
    ~web:(finds [ bridge; tower ])
    (fun t ->
      search t "tower";
      press t "Tower Bridge";
      press t "Find a place";
      shows t "Recent";
      shortcut t "Escape";
      hides t "Recent";
      shows t "51.50550, -0.07540";
      shortcut t "Escape";
      hides t "51.50550, -0.07540";
      shows t {|query ""|};
      shows t {|item "Favorite" disabled|})

(* A favorite as Maps first kept them, in its file's text, which any system
   has: on Haiku it is taken in as the kind it keeps now. *)
let keep_favorite folder (place : Place.t) =
  List.iter
    (fun path ->
      let path = List.fold_left Filename.concat folder path in
      if not (Sys.file_exists path) then Sys.mkdir path 0o755)
    [ [ "Maps" ]; [ "Maps"; "Favorites" ] ];
  write
    (List.fold_left Filename.concat folder [ "Maps"; "Favorites"; place.name ])
    (Place.to_text place)

let home : Place.t =
  {
    name = "My towers";
    kind = "House";
    where = "Kyiv";
    latitude = 50.45;
    longitude = 30.52;
    across = None;
    osm = "";
  }

let favorites =
  Alcotest.test_case "favorites are listed, found and dropped" `Quick (fun () ->
      in_folder @@ fun folder ->
      keep_favorite folder home;
      run ~web:(finds [ bridge ]) folder (fun t ->
          press t "Find a place";
          shows t "Favorites";
          shows t "My towers";
          search t "tower";
          shows t "Places";
          press t "My towers";
          shows t "Remove from favorites";
          press t "Find a place";
          hides t "Recent";
          shortcut t "Escape";
          press t "Remove from favorites";
          shows t "Add to favorites");
      run folder (fun t ->
          press t "Find a place";
          hides t "Favorites";
          shows t "Recent";
          shows t "My towers"))

let adds_favorite =
  Alcotest.test_case "a place is made a favorite, and kept" `Quick (fun () ->
      in_folder @@ fun folder ->
      (match
         Guitype_haiku.Attribute.write ~name:"Maps:Test" folder (String "")
       with
      | Ok () -> ()
      | Error (`Storage _) -> Alcotest.skip ());
      run ~web:(finds [ bridge ]) folder (fun t ->
          search t "tower";
          press t "Tower Bridge";
          press t "Favorite";
          shows t "Remove from favorites");
      run folder (fun t ->
          press t "Find a place";
          shows t "Favorites";
          hides t "Recent";
          press t "Tower Bridge";
          shows t "51.50550, -0.07540"))

let zoom_after t f =
  f ();
  t.pass 1000;
  (left_at t).zoom

let zooms =
  test "the map zooms by menu, button, wheel and double click" (fun t ->
      let zoomed what expected f = near what expected (zoom_after t f) in
      zoomed "in" 3. (fun () -> press t "Zoom in");
      zoomed "out" 2. (fun () -> press t "Zoom out");
      zoomed "twice at once" 4. (fun () ->
          shortcut t "Alt+=";
          shortcut t "Alt+=");
      zoomed "the button" 5. (fun () -> point t Pressed (378., 140.));
      zoomed "the other" 4. (fun () -> point t Pressed (378., 164.));
      zoomed "the wheel" 3.5 (fun () -> point t (Scrolled 1.) (50., 50.));
      zoomed "two clicks" 4.5 (fun () -> point t Double_pressed (50., 50.));
      zoomed "no further out" Tiles.Camera.least (fun () ->
          point t (Scrolled 100.) (200., 100.));
      zoomed "no further in" Tiles.Camera.most (fun () ->
          point t (Scrolled (-100.)) (200., 100.)))

let drags =
  test "the map is dragged" (fun t ->
      let latitude, longitude = middle t in
      point t Pressed (200., 100.);
      point t Dragged (180., 100.);
      point t Dragged (150., 100.);
      point t Released (150., 100.);
      let latitude', longitude' = middle t in
      near "as far as the pointer"
        (longitude +. (50. *. 360. /. 2048.))
        longitude';
      near "and no other way" latitude latitude';
      point t Dragged (100., 100.);
      near "and then let go" longitude' (snd (middle t)))

let keeps_view =
  Alcotest.test_case "it opens where it was left" `Quick (fun () ->
      in_folder @@ fun folder ->
      let at : Tiles.Camera.t = { x = 0.6; y = 0.35; zoom = 9.5 } in
      start_at folder at;
      run folder (fun t ->
          let left = left_at t in
          near "across" at.x left.x;
          near "down" at.y left.y;
          near "zoom" at.zoom left.zoom);
      write (view_file folder) "0.6 nonsense";
      run folder (fun t -> near "or on the world" 2. (left_at t).zoom))

let what_is_here =
  test "the right button asks what is there" (fun t ->
      point t Secondary_pressed (250., 100.);
      shows t "Dropped pin";
      press t "Copy location";
      check_texts "where it was pressed" [ "44.92996, 19.58906" ] !(t.copied);
      (t.web :=
         fun url ->
           if is_nearest url then
             answer [ found "Villa" ~city:"Sassuolo" (10.7, 44.1) ]
           else Unreachable);
      point t Secondary_pressed (250., 100.);
      hides t "Dropped pin";
      shows t "Villa";
      shows t "Sassuolo";
      shows t "44.92996, 19.58906")

(* The map. *)

let template = "https://tiles.openfreemap.org/made/{z}/{x}/{y}.pbf"
let planet = Printf.sprintf {|{"tiles":["%s"]}|} template
let is_planet url = String.ends_with ~suffix:"/planet" url
let is_tile url = holds url "/made/"

(* The middle of a tile, as near as there are any. *)
let in_tile : Tiles.Camera.t =
  let middle = 8192.5 /. 16384. in
  { x = middle; y = middle; zoom = 14. }

let named layer ?id tags =
  Answer
    (Made_tile.to_string [ (layer, [ Made_tile.point ?id tags (0.5, 0.5) ]) ])

let town = named "place" [ ("class", "town"); ("name", "Smallville") ]
let museum = named "poi" ~id:72 [ ("class", "museum"); ("name", "Tiny Museum") ]

let maps_with tile url =
  if is_planet url then Answer planet
  else if holds url "/made/14/8192/8192.pbf" then tile
  else if is_tile url then Missing
  else Unreachable

let at_tile name ~web f =
  Alcotest.test_case name `Quick (fun () ->
      in_folder @@ fun folder ->
      start_at folder in_tile;
      run ~web folder (fun t -> f folder t))

(* The name is on the map once its picture is drawn. *)
let click_name t name =
  t.until ("named " ^ name) (fun () ->
      click t (200., 100.);
      has t name)

let opens_named =
  at_tile "a town's name on the map opens it" ~web:(maps_with town) (fun _ t ->
      click_name t "Smallville";
      shows t "Town";
      shows t {|query "Smallville"|};
      check_texts "its address is not asked" [] (asked_of t "photon"))

let opens_sight =
  at_tile "a sight's name opens it, with its address and details"
    ~web:(fun url ->
      if is_nearest url then
        answer [ found "Number 9" ~city:"Equator" (0., 0.) ]
      else if is_element url then Answer site
      else maps_with museum url)
    (fun _ t ->
      click t (20., 20.);
      hides t "Tiny Museum";
      click_name t "Tiny Museum";
      shows t "Museum";
      shows t "9 High Street";
      hides t "Number 9";
      check_texts "by its element"
        [ "https://api.openstreetmap.org/api/0.6/way/7.json" ]
        (asked_of t "openstreetmap");
      press t "Copy name, address and coordinates";
      Alcotest.(check bool)
        "with its address" true
        (List.exists
           (fun text -> holds text "Tiny Museum\nEquator")
           !(t.copied)))

let drag_opens_nothing =
  at_tile "a drag that ends on a name opens nothing" ~web:(maps_with town)
    (fun _ t ->
      click_name t "Smallville";
      shortcut t "Escape";
      point t Pressed (180., 100.);
      point t Dragged (200., 100.);
      point t Released (200., 100.);
      hides t "Smallville")

let unreached = "The map could not be reached"

let offline =
  at_tile "a map not reached says so, and is tried again"
    ~web:(fun _ -> Unreachable)
    (fun _ t ->
      shows t unreached;
      t.web := maps_with town;
      t.pass 15_100;
      hides t unreached;
      click_name t "Smallville";
      (t.web := fun _ -> Unreachable);
      shortcut t "Escape";
      press t "Zoom out";
      t.pass 1000;
      t.until "unreached again" (fun () -> has t unreached))

let tiles_return =
  at_tile "tiles not reached are asked for again"
    ~web:(fun url -> if is_tile url then Unreachable else maps_with town url)
    (fun _ t ->
      shows t unreached;
      t.web := maps_with town;
      t.pass 15_100;
      hides t unreached;
      click_name t "Smallville")

let keeps_tiles =
  Alcotest.test_case "what was seen of the map is there with no network" `Quick
    (fun () ->
      in_folder @@ fun folder ->
      start_at folder in_tile;
      run ~web:(maps_with town) folder (fun t -> click_name t "Smallville");
      run folder (fun t ->
          click_name t "Smallville";
          check_texts "no tile is asked for again" [] (asked_of t "/made/")))

let four_at_once =
  let gate, let_through = Eio.Promise.create () in
  at_tile "at most four tiles come at once"
    ~web:(fun url -> if is_tile url then Later gate else maps_with town url)
    (fun _ t ->
      let asked () = List.length (asked_of t "/made/") in
      Alcotest.(check int) "four" 4 (asked ());
      Eio.Promise.resolve let_through Missing;
      Headless.settle t.screen;
      Alcotest.(check int) "then the rest" 9 (asked ()))

let credits =
  test "the map's credit opens whose it is" (fun t ->
      point t Pressed (380., 195.);
      check_texts "opened" [ "https://openfreemap.org" ] !(t.opened))

let () =
  Alcotest.run "screens"
    [
      ( "search",
        [
          opens;
          searches;
          chooses;
          chooses_by_key;
          finds_nothing;
          too_short;
          answers_late;
        ] );
      ("a place", [ details; escapes; what_is_here; favorites; adds_favorite ]);
      ("moving", [ zooms; drags; keeps_view ]);
      ( "the map",
        [
          opens_named;
          opens_sight;
          drag_opens_nothing;
          offline;
          tiles_return;
          keeps_tiles;
          four_at_once;
          credits;
        ] );
    ]
