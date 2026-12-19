type t = {
  name : string;
  kind : string;
  where : string;
  latitude : float;
  longitude : float;
  across : (float * float) option;
  osm : string;
}

let same a b =
  let near a b = Float.abs (a -. b) < 0.002 in
  String.equal a.name b.name && String.equal a.kind b.kind
  && near a.latitude b.latitude
  && near a.longitude b.longitude

let called text { name; _ } =
  let text = String.lowercase_ascii text in
  let name = String.lowercase_ascii name in
  let length = String.length text in
  let rec at i =
    i + length <= String.length name
    && (String.equal (String.sub name i length) text || at (i + 1))
  in
  at 0

let coordinates { latitude; longitude; _ } =
  Printf.sprintf "%.5f, %.5f" latitude longitude

let away ~latitude ~longitude t =
  let radians degrees = degrees *. Float.pi /. 180. in
  let half a b = Float.sin (radians (b -. a) /. 2.) ** 2. in
  let a =
    half latitude t.latitude
    +. Float.cos (radians latitude)
       *. Float.cos (radians t.latitude)
       *. half longitude t.longitude
  in
  let km = 12742. *. Float.asin (Float.sqrt (Float.min 1. a)) in
  if km < 1. then Printf.sprintf "%.0f m" (Float.round (km *. 100.) *. 10.)
  else if km < 10. then Printf.sprintf "%.1f km" km
  else Printf.sprintf "%.0f km" km

let one_line text = String.map (function '\n' -> ' ' | c -> c) text

(* Its OpenStreetMap element follows the numbers, where it has one: a place
   kept before Maps knew them has none. *)
let to_text { name; kind; where; latitude; longitude; across; osm } =
  let west, east = Option.value across ~default:(0., 0.) in
  Printf.sprintf "%s\n%s\n%s\n%f %f %f %f%s\n" (one_line name) (one_line where)
    (one_line kind) latitude longitude west east
    (if String.equal osm "" then "" else " " ^ osm)

let of_text text =
  match String.split_on_char '\n' text with
  | name :: where :: kind :: numbers :: _ when not (String.equal name "") -> (
      let numbers, osm =
        match String.split_on_char ' ' numbers with
        | [ a; b; c; d; osm ] -> ([ a; b; c; d ], osm)
        | numbers -> (numbers, "")
      in
      match List.map Float.of_string_opt numbers with
      | [ Some latitude; Some longitude; Some west; Some east ] ->
          let across = if east > west then Some (west, east) else None in
          Some { name; kind; where; latitude; longitude; across; osm }
      | _ -> None)
  | _ -> None

let to_attributes { name; kind; where; latitude; longitude; across; osm } =
  [
    ("Place:Name", name);
    ("Place:Where", where);
    ("Place:Kind", kind);
    ("Place:Position", Printf.sprintf "%f %f" latitude longitude);
    ( "Place:Across",
      Option.fold across ~none:"" ~some:(fun (west, east) ->
          Printf.sprintf "%f %f" west east) );
    ("Place:Element", osm);
  ]

let of_attributes attribute =
  let text name = Option.value (attribute name) ~default:"" in
  let pair name =
    match
      List.map Float.of_string_opt (String.split_on_char ' ' (text name))
    with
    | [ Some a; Some b ] -> Some (a, b)
    | _ -> None
  in
  match (text "Place:Name", pair "Place:Position") with
  | "", _ | _, None -> None
  | name, Some (latitude, longitude) ->
      Some
        {
          name;
          kind = text "Place:Kind";
          where = text "Place:Where";
          latitude;
          longitude;
          across =
            (match pair "Place:Across" with
            | Some (west, east) when east > west -> Some (west, east)
            | Some _ | None -> None);
          osm = text "Place:Element";
        }
