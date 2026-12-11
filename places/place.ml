type t = {
  name : string;
  kind : string;
  where : string;
  latitude : float;
  longitude : float;
  across : (float * float) option;
}

let same a b =
  let near a b = Float.abs (a -. b) < 0.002 in
  String.equal a.name b.name && near a.latitude b.latitude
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

let to_text { name; kind; where; latitude; longitude; across } =
  let west, east = Option.value across ~default:(0., 0.) in
  Printf.sprintf "%s\n%s\n%s\n%f %f %f %f\n" (one_line name) (one_line where)
    (one_line kind) latitude longitude west east

let of_text text =
  match String.split_on_char '\n' text with
  | name :: where :: kind :: numbers :: _ when not (String.equal name "") -> (
      match List.map Float.of_string_opt (String.split_on_char ' ' numbers) with
      | [ Some latitude; Some longitude; Some west; Some east ] ->
          let across = if east > west then Some (west, east) else None in
          Some { name; kind; where; latitude; longitude; across }
      | _ -> None)
  | _ -> None
