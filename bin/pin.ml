(* The pin on a place, and the star of a favorite. *)

module Drawing = Guitype.Drawing
module Color = Guitype.Color

let rgb red green blue : Drawing.color = Rgb (Color.rgb ~red ~green ~blue)
let red = rgb 208 44 44

let has words kind =
  List.exists
    (fun word -> List.mem word words)
    (String.split_on_char ' ' (String.lowercase_ascii kind))

let color kind =
  if has [ "park"; "garden"; "wood"; "forest"; "nature"; "peak" ] kind then
    rgb 74 143 60
  else if has [ "station"; "stop"; "halt"; "aerodrome"; "ferry"; "subway" ] kind
  then rgb 45 103 178
  else if has [ "restaurant"; "cafe"; "pub"; "bar"; "fast" ] kind then
    rgb 206 124 32
  else if
    has
      [
        "attraction";
        "museum";
        "artwork";
        "monument";
        "gallery";
        "castle";
        "hotel";
        "theatre";
      ]
      kind
  then rgb 138 88 165
  else if
    has
      [
        "city";
        "town";
        "village";
        "country";
        "state";
        "suburb";
        "borough";
        "administrative";
      ]
      kind
  then rgb 100 100 112
  else red

let draw ~height color (tip : Drawing.point) =
  let scale = height /. 33. in
  let at x y : Drawing.point =
    { x = tip.x +. (x *. scale); y = tip.y +. (y *. scale) }
  in
  let shape : Drawing.path =
    [
      Move_to tip;
      Curve_to (at (-2.) (-9.), at (-11.) (-13.), at (-11.) (-22.));
      Curve_to (at (-11.) (-28.), at (-6.) (-33.), at 0. (-33.));
      Curve_to (at 6. (-33.), at 11. (-28.), at 11. (-22.));
      Curve_to (at 11. (-13.), at 2. (-9.), tip);
      Close;
    ]
  in
  [
    Drawing.fill color shape;
    Drawing.stroke (Mixed (color, Rgb Color.black, 0.3)) ~width:1. shape;
    Drawing.fill (Rgb Color.white)
      (Drawing.circle (at 0. (-22.)) ~radius:(4. *. scale));
  ]

(* Hollow, it is a place that could be one. *)
let star ?(filled = true) ~radius (middle : Drawing.point) =
  let corner i : Drawing.point =
    let angle = (Float.of_int i *. Float.pi /. 5.) -. (Float.pi /. 2.) in
    let out = if i land 1 = 0 then radius else radius *. 0.45 in
    {
      x = middle.x +. (Float.cos angle *. out);
      y = middle.y +. (Float.sin angle *. out);
    }
  in
  let shape = Drawing.polygon (List.init 10 corner) in
  if filled then
    [
      Drawing.fill (rgb 240 180 30) shape;
      Drawing.stroke (rgb 170 115 10) ~width:1. shape;
    ]
  else
    [ Drawing.stroke (Faded (Document_text, 0.45)) ~width:(radius /. 7.) shape ]
