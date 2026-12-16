module Drawing = Guitype.Drawing
module Tile = Tiles.Tile

let land_ = 0xf5f2ea
let water = 0xa9d0ec
let paper = 0xfdfcf8
let any (_ : Tile.feature) = true
let is key values f = List.mem (Tile.tag key f) values
let ( &&& ) p q f = p f && q f
let no p f = not (p f)

let number key f =
  Option.value (Float.of_string_opt (Tile.tag key f)) ~default:0.

let ground sheet zoom =
  let area = Sheet.area sheet in
  Sheet.fill sheet land_;
  let use c classes = area "landuse" c (is "class" classes) in
  let cover c classes = area "landcover" c (is "class" classes) in
  use
    (if zoom < 12. then 0xece7dd else 0xf0ece3)
    [ "residential"; "suburb"; "neighbourhood"; "quarter" ];
  use 0xece8ee [ "industrial"; "railway" ];
  use 0xf3eadb [ "commercial"; "retail" ];
  use 0xf6e6e4 [ "hospital" ];
  use 0xf1ebd3 [ "school"; "university"; "college"; "kindergarten" ];
  if zoom >= 8. then area "park" 0xdcebc8 any;
  cover 0xdcebc8 [ "grass"; "farmland"; "wetland" ];
  cover 0xcbe2b6 [ "wood" ];
  cover 0xf3e9c6 [ "sand" ];
  cover 0xf7fafb [ "ice" ];
  area "landcover" 0xcfe7b9
    (is "subclass" [ "park"; "garden"; "recreation_ground" ]);
  use 0xd3e4c4 [ "cemetery" ];
  use 0xbfe0b4 [ "pitch"; "playground"; "stadium"; "track" ]

let waters sheet ~scale =
  let open_ = no (is "brunnel" [ "tunnel" ]) in
  Sheet.area sheet "water" water open_;
  Sheet.line sheet "waterway" water ~width:(1.6 *. scale) open_

let built sheet zoom ~scale =
  Sheet.area sheet "aeroway" 0xe3e1e6 any;
  Sheet.line sheet "aeroway" 0xd4d2da ~width:(5. *. scale)
    (is "class" [ "runway" ]);
  Sheet.area sheet "transportation" 0xfaf8f3 any;
  if zoom >= 14.5 then Sheet.area sheet "building" 0xe4ded2 ~edge:0xd0c8b8 any
  else if zoom >= 13.5 then Sheet.area sheet "building" 0xebe6db any

let borders sheet =
  let level = number "admin_level" in
  let on_land = no (is "maritime" [ "1" ]) in
  Sheet.line sheet "boundary" 0xa79bb5 ~width:1.1
    (on_land &&& fun f -> level f <= 2.);
  Sheet.line sheet "boundary" 0xbdb3c6 ~width:0.8 ~dash:4.
    (on_land &&& fun f -> level f > 2. && level f <= 4.)

type road = {
  class_ : string;
  width : float; (* at zoom 14 *)
  from : float; (* the zoom it shows from *)
  fill : int;
  edge : int;
}

let white = 0xffffff

(* The least of them first, under the rest. *)
let roads =
  let road class_ width from fill edge = { class_; width; from; fill; edge } in
  [
    road "service" 1.7 14.2 white 0xdad4c8;
    road "minor" 3.6 12.6 white 0xd8d1c4;
    road "tertiary" 4.6 11.2 white 0xd2cabb;
    road "secondary" 5.6 9.5 0xfdeeb5 0xdcc684;
    road "primary" 6.2 8. 0xfbdc94 0xd9b566;
    road "trunk" 6.8 6. 0xf9c983 0xd4a052;
    road "motorway" 7.4 4.5 0xf3b06c 0xcb863f;
  ]

type level = Tunnel | Ground | Bridge

let on level (f : Tile.feature) =
  match (Tile.tag "brunnel" f, level) with
  | "tunnel", Tunnel | "bridge", Bridge -> true
  | ("tunnel" | "bridge"), _ -> false
  | _, Ground -> true
  | _, (Tunnel | Bridge) -> false

let is_line (f : Tile.feature) =
  match f.kind with Line -> true | Point | Area -> false

let way classes ~ramp level =
  is_line &&& is "class" classes
  &&& (fun f -> Bool.equal (String.equal (Tile.tag "ramp" f) "1") ramp)
  &&& on level

let edges sheet zoom ~scale level =
  let line = Sheet.line sheet "transportation" in
  List.iter
    (fun { class_; width; from; edge; _ } ->
      if zoom >= Float.max from 10.5 then
        List.iter
          (fun ramp ->
            let width =
              Float.max 0.9 (width *. scale *. if ramp then 0.65 else 1.)
            in
            line
              (match level with Tunnel -> 0xe2ddd2 | Ground | Bridge -> edge)
              ~width:(width +. if width > 2. then 1.4 else 0.9)
              (way [ class_ ] ~ramp level))
          [ true; false ])
    roads

let surfaces sheet zoom ~scale level =
  let line = Sheet.line sheet "transportation" in
  List.iter
    (fun { class_; width; from; fill; _ } ->
      let color =
        match level with
        | Tunnel -> if fill = white then 0xf7f5ef else 0xfaf0dc
        | Ground | Bridge ->
            if fill = white && zoom < 10.5 then 0xe0d9cc else fill
      in
      if zoom >= from then
        List.iter
          (fun ramp ->
            let width =
              Float.max 0.9 (width *. scale *. if ramp then 0.65 else 1.)
            in
            line color ~width (way [ class_ ] ~ramp level))
          [ true; false ])
    roads

let rails sheet zoom level =
  let line ?dash = Sheet.line sheet ?dash "transportation" in
  let rail = way [ "rail"; "transit" ] ~ramp:false level in
  let is_yard f = not (String.equal (Tile.tag "service" f) "") in
  let grown = Float.pow 1.2 (zoom -. 14.) in
  if zoom >= 11. then (
    line 0xa39da6 ~width:(1.3 *. grown) (rail &&& no is_yard);
    if zoom >= 13. then (
      line 0xe9e6ea ~width:(0.7 *. grown) ~dash:5. (rail &&& no is_yard);
      line 0xc2bcc4 ~width:0.7 (rail &&& is_yard)))

let ways sheet zoom ~scale =
  let line ?dash = Sheet.line sheet ?dash "transportation" in
  line 0x86aecb ~width:0.8 ~dash:5. (is "class" [ "ferry" ]);
  List.iter
    (fun level ->
      (match level with
      | Ground when zoom >= 14.8 ->
          line 0xc9b797 ~dash:2.2
            ~width:(0.9 *. Float.pow 1.2 (zoom -. 14.))
            (way [ "path"; "track" ] ~ramp:false level)
      | Tunnel | Ground | Bridge -> ());
      edges sheet zoom ~scale level;
      surfaces sheet zoom ~scale level;
      match level with
      | Tunnel -> ()
      | Ground | Bridge -> rails sheet zoom level)
    [ Tunnel; Ground; Bridge ]

(* A size, at the font's usual one. *)
let face ?(bold = false) ?(italic = false) ?(paper = paper) ink size :
    Sheet.face =
  { size = size *. Drawing.font_size () /. 12.; bold; italic; ink; paper }

let name ~language f =
  let given key = match Tile.tag key f with "" -> None | name -> Some name in
  let rec first = function
    | [] -> ""
    | key :: rest -> (
        match given key with Some name -> name | None -> first rest)
  in
  first [ "name:" ^ language; "name:latin"; "name" ]

let ranked rank l =
  List.stable_sort (fun a b -> Float.compare (rank a) (rank b)) l

let places =
  [
    "continent";
    "country";
    "city";
    "state";
    "town";
    "village";
    "suburb";
    "quarter";
    "neighbourhood";
    "hamlet";
  ]

let place_face zoom f =
  let rank = number "rank" f in
  let between least most = zoom >= least && zoom <= most in
  let big = 0x2f2c33 and part = 0x6b6478 and land_ = 0x6a5f7c in
  match Tile.tag "class" f with
  | "continent" when zoom <= 2.5 -> Some (face ~bold:true land_ 14., 6.)
  | "country" when zoom <= 8. -> Some (face ~bold:true land_ 13.5, 6.)
  | "state" when between 5. 9. -> Some (face ~bold:true land_ 11., 6.)
  | "city" when zoom <= 14.5 && rank <= zoom +. 4. ->
      let size = if rank < 4. then 17. else if rank < 8. then 14. else 12.5 in
      Some (face ~bold:true big size, 6.)
  | "town" when between 8. 15. -> Some (face ~bold:true big 12.5, 6.)
  | "village" when zoom >= 10.5 -> Some (face big 11., 6.)
  | ("suburb" | "quarter") when between 11. 15.8 ->
      Some (face ~bold:true part 12.5, 10.)
  | ("neighbourhood" | "hamlet") when between 13. 16.5 ->
      Some (face part 11., 10.)
  | _ -> None

let name_places sheet zoom ~name =
  let order (f, _) =
    let class_ = Tile.tag "class" f in
    let at = List.find_index (String.equal class_) places in
    (Float.of_int (Option.value at ~default:99) *. 100.) +. number "rank" f
  in
  List.iter
    (fun (f, p) ->
      match (name f, place_face zoom f) with
      | "", _ | _, None -> ()
      | name, Some (face, pad) ->
          if Sheet.once sheet name p ~far:60. then
            ignore (Sheet.name sheet face ~pad ~feature:f p name : bool))
    (ranked order (Sheet.points sheet "place"))

let name_waters sheet ~name =
  let face = face ~italic:true ~paper:0xc3dff2 0x3c77a3 12. in
  let layer = "water_name" in
  List.iter
    (fun (f, p) ->
      let name = name f in
      if (not (String.equal name "")) && Sheet.once sheet name p ~far:300. then
        ignore (Sheet.name sheet face ~feature:f p name : bool))
    (Sheet.points sheet layer);
  List.iter
    (fun (f, points) ->
      let name = name f in
      let middle = points.(Array.length points / 2) in
      if
        (not (String.equal name ""))
        && Sheet.once sheet name middle ~far:500.
        && not (Sheet.along sheet face points name)
      then Sheet.again sheet name)
    (Sheet.paths sheet layer)

(* Its color, and how far it goes before others, if it shows. *)
let sight zoom f =
  match (Tile.tag "class" f, Tile.tag "subclass" f) with
  | "railway", ("tram_stop" | "subway_entrance") -> None
  | "railway", _ -> Some (0x3465a4, -1000.)
  | ("park" | "garden" | "zoo" | "stadium"), _ -> Some (0x4d8b3b, -500.)
  | "hospital", "hospital" -> Some (0xc04848, -300.)
  | ( ( "attraction" | "museum" | "castle" | "monument" | "theatre"
      | "art_gallery" ),
      _ ) ->
      Some (0x8a5a9c, -100.)
  | ("college" | "library" | "town_hall"), _ -> Some (0x8a7440, 0.)
  | ("restaurant" | "cafe" | "bar" | "beer" | "fast_food"), _ when zoom >= 16.
    ->
      Some (0xc27522, 300.)
  | ("lodging" | "grocery" | "shop" | "cinema"), _ when zoom >= 16. ->
      Some (0x4a7d8c, 350.)
  | _ -> None

let name_sights sheet zoom ~name =
  let most =
    if zoom < 14.5 then 6.
    else if zoom < 15.5 then 12.
    else if zoom < 16.5 then 25.
    else 80.
  in
  let shown (f, p) =
    match (sight zoom f, name f) with
    | None, _ | _, "" -> None
    | Some (color, first), name ->
        let rank = number "rank" f in
        if first > -1000. && rank > most then None
        else Some (first +. rank, color, f, p, name)
  in
  if zoom >= 13.5 then
    List.iter
      (fun (_, color, f, p, name) ->
        if Sheet.once sheet name p ~far:120. then
          ignore
            (Sheet.name sheet (face color 10.) ~pad:3. ~dot:color ~feature:f p
               name
              : bool))
      (ranked
         (fun (rank, _, _, _, _) -> rank)
         (List.filter_map shown (Sheet.points sheet "poi")))

let name_roads sheet zoom ~name =
  let classes =
    [ "motorway"; "trunk"; "primary"; "secondary"; "tertiary"; "minor" ]
  in
  let shown (f, points) =
    let class_ = Tile.tag "class" f in
    match (List.find_index (String.equal class_) classes, name f) with
    | None, _ | _, "" -> None
    | Some i, name ->
        let from = if i >= 5 then 14.3 else if i >= 4 then 13.7 else 12.5 in
        if zoom < from then None else Some (i, points, name)
  in
  List.iter
    (fun (i, points, name) ->
      let face =
        if i <= 3 then face ~paper:0xfdf3d2 0x57524a 10.5
        else face ~paper:white 0x57524a 9.5
      in
      if
        Sheet.once sheet name points.(Array.length points / 2) ~far:220.
        && not (Sheet.along sheet face points name)
      then Sheet.again sheet name)
    (ranked
       (fun (i, _, _) -> Float.of_int i)
       (List.filter_map shown (Sheet.paths sheet "transportation_name")))

type spot = {
  name : string;
  kind : string;
  id : int;
  at : Drawing.point;
  box : Drawing.rect;
}

(* What a feature is, as a person says it: its subclass, or else its class. *)
let kind f =
  let said =
    match (Tile.tag "subclass" f, Tile.tag "class" f) with
    | "", class_ -> class_
    | subclass, _ -> subclass
  in
  String.capitalize_ascii (String.map (function '_' -> ' ' | c -> c) said)

let draw ~language ~camera ~width ~height tiles =
  let sheet = Sheet.make ~camera ~width ~height tiles in
  let zoom = camera.zoom in
  let scale = Float.pow 1.45 (zoom -. 14.) in
  let name = name ~language in
  ground sheet zoom;
  waters sheet ~scale;
  built sheet zoom ~scale;
  borders sheet;
  ways sheet zoom ~scale;
  name_places sheet zoom ~name;
  name_waters sheet ~name;
  name_sights sheet zoom ~name;
  name_roads sheet zoom ~name;
  let pois = List.map fst (Sheet.points sheet "poi") in
  ( Sheet.shapes sheet,
    List.map
      (fun ({ box; at; feature; text } : Sheet.spot) ->
        let id = if List.memq feature pois then feature.id else 0 in
        { name = text; kind = kind feature; id; at; box })
      (Sheet.spots sheet) )
