type error = [ `Unreadable ]

let server = "https://photon.komoot.io/"

let encoded text =
  let b = Buffer.create (String.length text) in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~') as c ->
          Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    text;
  Buffer.contents b

(* Near enough to sort by: the place itself is nobody's to know. *)
let search ~latitude ~longitude text =
  Printf.sprintf "%sapi/?q=%s&limit=12&lat=%.2f&lon=%.2f" server (encoded text)
    latitude longitude

let nearest ~latitude ~longitude =
  Printf.sprintf "%sreverse?lat=%.5f&lon=%.5f" server latitude longitude

module Json = Yojson.Safe

let member key : Json.t -> Json.t = function
  | `Assoc fields -> Option.value (List.assoc_opt key fields) ~default:`Null
  | _ -> `Null

let text key json = match member key json with `String text -> text | _ -> ""
let items : Json.t -> Json.t list = function `List items -> items | _ -> []

let number : Json.t -> float option = function
  | `Float n -> Some n
  | `Int n -> Some (Float.of_int n)
  | _ -> None

let kind properties =
  match text "osm_value" properties with
  | "yes" | "house" -> ""
  | kind ->
      String.capitalize_ascii (String.map (function '_' -> ' ' | c -> c) kind)

let place feature : Place.t option =
  let properties = member "properties" feature in
  let street =
    match (text "housenumber" properties, text "street" properties) with
    | _, "" -> ""
    | "", street -> street
    | number, street -> number ^ " " ^ street
  in
  let name, street =
    match text "name" properties with
    | "" -> (street, "")
    | name -> (name, street)
  in
  let where =
    List.fold_left
      (fun where part ->
        if List.mem part ("" :: name :: where) then where else part :: where)
      []
      (street
      :: List.map
           (fun key -> text key properties)
           [ "city"; "state"; "country" ])
  in
  let across =
    match List.map number (items (member "extent" properties)) with
    | [ Some west; _; Some east; _ ] when east > west -> Some (west, east)
    | _ -> None
  in
  let osm =
    match (text "osm_type" properties, member "osm_id" properties) with
    | "N", `Int id -> Printf.sprintf "node/%d" id
    | "W", `Int id -> Printf.sprintf "way/%d" id
    | "R", `Int id -> Printf.sprintf "relation/%d" id
    | _ -> ""
  in
  match
    ( name,
      List.map number (items (member "coordinates" (member "geometry" feature)))
    )
  with
  | "", _ -> None
  | name, [ Some longitude; Some latitude ] ->
      Some
        {
          name;
          kind = kind properties;
          where = String.concat ", " (List.rev where);
          latitude;
          longitude;
          across;
          osm;
        }
  | _, _ -> None

let read answer =
  match Json.from_string answer with
  | exception Yojson.Json_error _ -> Error `Unreadable
  | json ->
      let alike (a : Place.t) (b : Place.t) =
        String.equal a.name b.name && String.equal a.where b.where
      in
      Ok
        (List.rev
           (List.fold_left
              (fun places feature ->
                match place feature with
                | Some place when not (List.exists (alike place) places) ->
                    place :: places
                | Some _ | None -> places)
              []
              (items (member "features" json))))
