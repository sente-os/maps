(* What the map looks like, from tiles of a few shapes each. *)

module Drawing = Guitype.Drawing
module Map_style = Style.Map_style

let side = 512.

(* A view of the middle of the one tile there is: the whole of it at a whole
   zoom, less of it up to the next, and from 14, the last with tiles, on. *)
let draw ?(language = "en") ?(side = side) zoom layers =
  let z = Int.min 14 (Float.to_int zoom) in
  let middle = 0.5 /. Float.of_int (1 lsl z) in
  Map_style.draw ~language
    ~camera:{ x = middle; y = middle; zoom }
    ~width:side ~height:side
    [ ({ z; column = 0; row = 0 }, Made_tile.make layers) ]

let hex : Drawing.color -> int = function
  | Rgb c -> Guitype.Color.packed c
  | _ -> Alcotest.fail "a color of the system's on the map"

let shapes (drawing, (_ : Map_style.spot list)) =
  List.filter_map
    (function Drawing.Shape shape -> Some shape | Area _ -> None)
    drawing

let fills drawn =
  List.filter_map
    (function Drawing.Fill (c, path) -> Some (hex c, path) | _ -> None)
    (shapes drawn)

type stroke = { color : int; width : float; path : Drawing.path }

let strokes drawn =
  List.filter_map
    (function
      | Drawing.Stroke (c, width, _, path) ->
          Some { color = hex c; width; path }
      | _ -> None)
    (shapes drawn)

let fill_colors drawn = List.map fst (fills drawn)
let stroke_colors drawn = List.map (fun { color; _ } -> color) (strokes drawn)
let names (_, spots) = List.map (fun (s : Map_style.spot) -> s.name) spots
let color = Alcotest.testable (fun f c -> Format.fprintf f "0x%06x" c) Int.equal
let colors = Alcotest.(list color)
let land_ = 0xf5f2ea
let square = [ (0.3, 0.3); (0.7, 0.3); (0.7, 0.7); (0.3, 0.7) ]
let across = [ (0.2, 0.5); (0.8, 0.5) ]
let of_class ?(more = []) class_ = ("class", class_) :: more
let road ?more class_ = Made_tile.line (of_class ?more class_) across
let roads features = [ ("transportation", features) ]

(* A table of what is drawn of one thing from one zoom to the next. *)
let at_zooms what seen layers expected =
  List.iter
    (fun (zoom, expected) ->
      Alcotest.check colors
        (Printf.sprintf "%s at %g" what zoom)
        expected
        (seen (draw zoom layers)))
    expected

let over_land what layers expected =
  at_zooms what fill_colors layers
    (List.map (fun (zoom, colors) -> (zoom, land_ :: colors)) expected)

let empty () =
  let drawing, spots = draw 5. [] in
  Alcotest.check colors "land alone" [ land_ ] (fill_colors (drawing, spots));
  Alcotest.(check int) "nothing else" 1 (List.length drawing);
  Alcotest.(check int) "no names" 0 (List.length spots)

let ground () =
  let use layer class_ =
    [ (layer, [ Made_tile.area (of_class class_) [ square ] ]) ]
  in
  over_land "homes"
    (use "landuse" "residential")
    [ (11.9, [ 0xece7dd ]); (12., [ 0xf0ece3 ]) ];
  over_land "a park"
    (use "park" "national_park")
    [ (7.9, []); (8., [ 0xdcebc8 ]) ];
  over_land "a wood" (use "landcover" "wood") [ (5., [ 0xcbe2b6 ]) ];
  over_land "a hospital" (use "landuse" "hospital") [ (13., [ 0xf6e6e4 ]) ];
  over_land "what the style does not know" (use "landuse" "military")
    [ (13., []) ];
  over_land "a layer it does not know" (use "housenumber" "wood") [ (14., []) ]

let water = 0xa9d0ec

let waters () =
  let tunnel = [ ("brunnel", "tunnel") ] in
  over_land "a lake and a hidden one"
    [
      ( "water",
        [
          Made_tile.area (of_class "lake") [ square ];
          Made_tile.area (of_class ~more:tunnel "lake") [ square ];
        ] );
    ]
    [ (3., [ water ]); (14., [ water ]) ];
  let river =
    [
      ( "waterway",
        [
          Made_tile.line (of_class "river") across;
          Made_tile.line (of_class ~more:tunnel "stream") across;
        ] );
    ]
  in
  at_zooms "a river" stroke_colors river [ (12., [ water ]) ];
  let moves =
    List.concat_map
      (fun { path; _ } ->
        List.filter (function Drawing.Move_to _ -> true | _ -> false) path)
      (strokes (draw 12. river))
  in
  Alcotest.(check int) "not the one in a tunnel" 1 (List.length moves)

let buildings () =
  let layers = [ ("building", [ Made_tile.area [] [ square ] ]) ] in
  over_land "a building" layers
    [ (13.4, []); (13.5, [ 0xebe6db ]); (14.5, [ 0xe4ded2 ]) ];
  at_zooms "its edge" stroke_colors layers [ (13.5, []); (14.5, [ 0xd0c8b8 ]) ]

let is_near = Alcotest.float 1.

let holes () =
  let inside = List.rev [ (0.4, 0.4); (0.6, 0.4); (0.6, 0.6); (0.4, 0.6) ] in
  let rings parts =
    match fills (draw 14. [ ("water", [ Made_tile.area [] parts ]) ]) with
    | [ _; (_, path) ] ->
        List.filter_map
          (function Drawing.Move_to p -> Some p | _ -> None)
          path
    | _ -> Alcotest.fail "not one shape on the land"
  in
  match rings [ square; inside ] with
  | [ outer; hole ] ->
      Alcotest.check is_near "where it is" (0.3 *. side) outer.x;
      Alcotest.check is_near "its island" (0.4 *. side) hole.x
  | rings -> Alcotest.failf "%d rings" (List.length rings)

let unseen () =
  let far = List.map (fun (x, y) -> (x /. 100., y /. 100.)) square in
  over_land "one past the edge, zoomed in"
    [ ("water", [ Made_tile.area [] [ far ] ]) ]
    [ (14., [ water ]); (17., []) ]

let road_colors () =
  let shows class_ expected =
    at_zooms class_ stroke_colors (roads [ road class_ ]) expected
  in
  shows "motorway"
    [ (4.4, []); (4.5, [ 0xf3b06c ]); (10.5, [ 0xcb863f; 0xf3b06c ]) ];
  shows "trunk" [ (5.9, []); (6., [ 0xf9c983 ]) ];
  shows "primary" [ (7.9, []); (8., [ 0xfbdc94 ]) ];
  shows "secondary" [ (9.4, []); (9.5, [ 0xfdeeb5 ]) ];
  shows "tertiary" [ (11.1, []); (11.2, [ 0xd2cabb; 0xffffff ]) ];
  shows "minor" [ (12.5, []); (12.6, [ 0xd8d1c4; 0xffffff ]) ];
  shows "service" [ (14.1, []); (14.2, [ 0xdad4c8; 0xffffff ]) ];
  shows "path" [ (14.7, []); (14.8, [ 0xc9b797 ]) ];
  shows "raceway" [ (17., []) ]

let road_order () =
  at_zooms "a street and a motorway" stroke_colors
    (roads [ road "motorway"; road "minor" ])
    [ (14., [ 0xd8d1c4; 0xcb863f; 0xffffff; 0xf3b06c ]) ];
  let more = [ ("brunnel", "bridge") ] in
  at_zooms "a street's bridge over a motorway" stroke_colors
    (roads [ road ~more "minor"; road "motorway" ])
    [ (14., [ 0xcb863f; 0xf3b06c; 0xd8d1c4; 0xffffff ]) ];
  let more = [ ("brunnel", "tunnel") ] in
  at_zooms "a motorway's tunnel under a street" stroke_colors
    (roads [ road "minor"; road ~more "motorway" ])
    [ (14., [ 0xe2ddd2; 0xfaf0dc; 0xd8d1c4; 0xffffff ]) ]

let road_widths () =
  let width ?more zoom class_ =
    match List.rev (strokes (draw zoom (roads [ road ?more class_ ]))) with
    | { width; _ } :: _ -> width
    | [] -> Alcotest.failf "no %s at %g" class_ zoom
  in
  let wider what a b =
    Alcotest.(check bool) what true (Float.compare a b > 0)
  in
  wider "closer" (width 16. "minor") (width 14. "minor");
  wider "greater" (width 14. "motorway") (width 14. "minor");
  wider "not a ramp" (width 14. "motorway")
    (width ~more:[ ("ramp", "1") ] 14. "motorway");
  match strokes (draw 14. (roads [ road "minor" ])) with
  | [ edge; surface ] -> wider "its edge shows" edge.width surface.width
  | _ -> Alcotest.fail "not an edge and a surface"

let rails () =
  let yard = [ ("service", "yard") ] in
  at_zooms "a railway" stroke_colors
    (roads [ road "rail" ])
    [ (10.9, []); (11., [ 0xa39da6 ]); (13., [ 0xa39da6; 0xe9e6ea ]) ];
  at_zooms "a yard" stroke_colors
    (roads [ road ~more:yard "rail" ])
    [ (12.9, []); (13., [ 0xc2bcc4 ]) ]

let borders () =
  let border ?(more = []) level =
    [ ("boundary", [ Made_tile.line (("admin_level", level) :: more) across ]) ]
  in
  let shows what layers expected =
    at_zooms what stroke_colors layers [ (6., expected) ]
  in
  shows "a country's" (border "2") [ 0xa79bb5 ];
  shows "a state's" (border "4") [ 0xbdb3c6 ];
  shows "a county's" (border "6") [];
  shows "one at sea" (border ~more:[ ("maritime", "1") ] "2") [];
  let steps level =
    List.concat_map (fun { path; _ } -> path) (strokes (draw 6. (border level)))
  in
  Alcotest.(check int) "a country's is whole" 2 (List.length (steps "2"));
  Alcotest.(check bool)
    "a state's is dashed" true
    (List.compare_length_with (steps "4") 20 > 0)

let middle = (0.5, 0.5)

let place ?(rank = "1") ?(at = middle) class_ name =
  Made_tile.point [ ("class", class_); ("rank", rank); ("name", name) ] at

let is_named what layers expected =
  List.iter
    (fun (zoom, expected) ->
      Alcotest.(check (list string))
        (Printf.sprintf "%s at %g" what zoom)
        expected
        (names (draw zoom layers)))
    expected

let place_names () =
  let shows ?rank class_ zooms =
    is_named class_
      [ ("place", [ place ?rank class_ "Here" ]) ]
      (List.map
         (fun (zoom, is_shown) -> (zoom, if is_shown then [ "Here" ] else []))
         zooms)
  in
  shows "continent" [ (2.5, true); (2.6, false) ];
  shows "country" [ (2., true); (8., true); (8.1, false) ];
  shows "state" [ (4.9, false); (5., true); (9.1, false) ];
  shows ~rank:"8" "city" [ (3.9, false); (4., true); (14.6, false) ];
  shows "town" [ (7.9, false); (8., true); (15.1, false) ];
  shows "village" [ (10.4, false); (10.5, true) ];
  shows "suburb" [ (10.9, false); (11., true); (15.9, false) ];
  shows "hamlet" [ (12.9, false); (13., true); (16.6, false) ];
  shows "isolated_dwelling" [ (14., false) ]

let languages () =
  let said ~language tags =
    names
      (draw ~language 10.
         [ ("place", [ Made_tile.point (("class", "city") :: tags) middle ]) ])
  in
  let kyiv =
    [ ("name", "Київ"); ("name:latin", "Kyiv"); ("name:de", "Kiew") ]
  in
  let check = Alcotest.(check (list string)) in
  check "its own" [ "Kiew" ] (said ~language:"de" kyiv);
  check "or in Latin letters" [ "Kyiv" ] (said ~language:"fi" kyiv);
  check "or as it is there" [ "Київ" ]
    (said ~language:"fi" [ ("name", "Київ") ]);
  check "or not at all" [] (said ~language:"fi" [])

let names_apart () =
  is_named "a city before a town, whichever is first"
    [ ("place", [ place "town" "Small"; place "city" "Large" ]) ]
    [ (10., [ "Large" ]) ];
  is_named "both with room"
    [ ("place", [ place ~at:(0.5, 0.2) "town" "Small"; place "city" "Large" ]) ]
    [ (10., [ "Small"; "Large" ]) ];
  is_named "one said twice, once"
    [ ("place", [ place "town" "Here"; place ~at:(0.5, 0.58) "town" "Here" ]) ]
    [ (10., [ "Here" ]) ];
  Alcotest.(check (list string))
    "a neighbour tile's is its own to name" []
    (names
       (draw ~side:(2. *. side) 10.
          [ ("place", [ place ~at:(0.5, -0.2) "town" "Here" ]) ]));
  is_named "one the edge would cut"
    [ ("place", [ place ~at:(0.5, 0.005) "town" "Here" ]) ]
    [ (10., []) ]

let sights () =
  let sight ?(rank = "1") ?(subclass = "") class_ =
    [
      ( "poi",
        [
          Made_tile.point ~id:71
            [
              ("class", class_);
              ("subclass", subclass);
              ("rank", rank);
              ("name", "Here");
            ]
            middle;
        ] );
    ]
  in
  let shows ?rank ?subclass class_ zooms =
    is_named class_
      (sight ?rank ?subclass class_)
      (List.map
         (fun (zoom, is_shown) -> (zoom, if is_shown then [ "Here" ] else []))
         zooms)
  in
  shows "museum" [ (13.4, false); (13.5, true) ];
  shows ~rank:"7" "museum" [ (14.4, false); (14.5, true) ];
  shows ~rank:"30" "museum" [ (16.4, false); (16.5, true) ];
  shows ~rank:"99" "railway" [ (13.5, true) ];
  shows ~subclass:"subway_entrance" "railway" [ (17., false) ];
  shows "cafe" [ (15.9, false); (16., true) ];
  shows "bench" [ (17., false) ];
  Alcotest.(check bool)
    "its dot" true
    (List.mem 0x8a5a9c (fill_colors (draw 14. (sight "museum"))))

let spots () =
  let layers =
    [
      ("place", [ place ~at:(0.5, 0.3) "suburb" "Old Town" ]);
      ( "poi",
        [
          Made_tile.point ~id:71
            [
              ("class", "attraction");
              ("subclass", "art_gallery");
              ("name", "Gallery");
            ]
            middle;
        ] );
    ]
  in
  match draw 14. layers with
  | _, [ gallery; town ] ->
      Alcotest.(check string) "its subclass" "Art gallery" gallery.kind;
      Alcotest.(check int) "its element" 71 gallery.id;
      Alcotest.check is_near "across" (side /. 2.) gallery.at.x;
      Alcotest.check is_near "down" (side /. 2.) gallery.at.y;
      Alcotest.(check bool)
        "its name is under its dot" true
        (Drawing.contains gallery.box
           { x = side /. 2.; y = (side /. 2.) +. 8. });
      Alcotest.(check string) "or its class" "Suburb" town.kind;
      Alcotest.(check int) "a town has no element" 0 town.id
  | _, spots -> Alcotest.failf "%d names" (List.length spots)

(* What is written in a color, as it reads from left to right. *)
let written ink drawn =
  let letters =
    List.filter_map
      (function
        | Drawing.Text { text; color; at; _ } when Int.equal (hex color) ink ->
            Some (at.x, text)
        | _ -> None)
      (shapes drawn)
  in
  String.concat ""
    (List.map snd (List.sort (fun (a, _) (b, _) -> Float.compare a b) letters))

let street_names () =
  let ink = 0x57524a in
  let street ?(places = across) class_ =
    [
      ( "transportation_name",
        [ Made_tile.line [ ("class", class_); ("name", "High St") ] places ] );
    ]
  in
  let check what expected zoom layers =
    Alcotest.(check string) what expected (written ink (draw zoom layers))
  in
  check "too far" "" 14.2 (street "minor");
  check "close enough" "High St" 14.3 (street "minor");
  check "a greater one sooner" "High St" 12.5 (street "primary");
  check "a path" "" 16. (street "path");
  check "too short for its name" "" 14.3
    (street ~places:[ (0.49, 0.5); (0.51, 0.5) ] "minor");
  check "one drawn from its right" "High St" 14.3
    (street ~places:(List.rev across) "minor")

let sea_names () =
  let sea =
    Made_tile.point [ ("class", "sea"); ("name", "Black Sea") ] middle
  in
  match draw 5. [ ("water_name", [ sea ]) ] with
  | _, [ spot ] ->
      Alcotest.(check (pair string string))
        "a sea" ("Black Sea", "Sea") (spot.name, spot.kind)
  | _, spots -> Alcotest.failf "%d names" (List.length spots)

let () =
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "style"
    [
      ( "shapes",
        [
          test "nothing is land" empty;
          test "ground is colored by its use" ground;
          test "water is blue, and hidden in a tunnel" waters;
          test "buildings come, then their edges" buildings;
          test "a lake keeps its island" holes;
          test "what is out of view is not drawn" unseen;
          test "borders are whole, dashed or none" borders;
        ] );
      ( "roads",
        [
          test "each shows from its zoom, in its color" road_colors;
          test "the greater is over, but for a bridge" road_order;
          test "widths follow the zoom and the class" road_widths;
          test "railways, then their ties and yards" rails;
        ] );
      ( "names",
        [
          test "places show between their zooms" place_names;
          test "a name is in the person's language" languages;
          test "names do not cross" names_apart;
          test "sights show by their rank and zoom" sights;
          test "a name can be chosen" spots;
          test "streets are named along them" street_names;
          test "seas are named" sea_names;
        ] );
    ]
