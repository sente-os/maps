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

module J = Wiretype

(* What Photon answers, as far as it is read here. *)

type properties = {
  name : string; [@default ""]
  osm_type : string; [@default ""]
  osm_id : int option;
  osm_value : string; [@default ""]
  housenumber : string; [@default ""]
  street : string; [@default ""]
  city : string; [@default ""]
  state : string; [@default ""]
  country : string; [@default ""]
  extent : float list; [@default []]  (** west, north, east, south *)
}
[@@deriving wiretype]

type geometry = { coordinates : float list  (** longitude, latitude *) }
[@@deriving wiretype]

type feature = { properties : properties; geometry : geometry }
[@@deriving wiretype]

type answer = { features : J.Value.t list [@default []] } [@@deriving wiretype]

let kind properties =
  match properties.osm_value with
  | "yes" | "house" -> ""
  | kind ->
      String.capitalize_ascii (String.map (function '_' -> ' ' | c -> c) kind)

let place { properties; geometry } : Place.t option =
  let street =
    match (properties.housenumber, properties.street) with
    | _, "" -> ""
    | "", street -> street
    | number, street -> number ^ " " ^ street
  in
  let name, street =
    match properties.name with "" -> (street, "") | name -> (name, street)
  in
  let where =
    List.fold_left
      (fun where part ->
        if List.mem part ("" :: name :: where) then where else part :: where)
      []
      [ street; properties.city; properties.state; properties.country ]
  in
  let across =
    match properties.extent with
    | [ west; _; east; _ ] when east > west -> Some (west, east)
    | _ -> None
  in
  let osm =
    match (properties.osm_type, properties.osm_id) with
    | "N", Some id -> Printf.sprintf "node/%d" id
    | "W", Some id -> Printf.sprintf "way/%d" id
    | "R", Some id -> Printf.sprintf "relation/%d" id
    | _ -> ""
  in
  match (name, geometry.coordinates) with
  | "", _ -> None
  | name, [ longitude; latitude ] ->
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

(* One that is no place hides no other. *)
let read answer =
  match J.Json.decode answer_shape answer with
  | Error (_ : J.Problem.t list) -> Error `Unreadable
  | Ok { features } ->
      let alike (a : Place.t) (b : Place.t) =
        String.equal a.name b.name && String.equal a.where b.where
      in
      Ok
        (List.rev
           (List.fold_left
              (fun places feature ->
                match
                  Option.bind
                    (Result.to_option (J.of_value feature_shape feature))
                    place
                with
                | Some place when not (List.exists (alike place) places) ->
                    place :: places
                | Some _ | None -> places)
              [] features))
