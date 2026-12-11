type t = { x : float; y : float; zoom : float }
type address = { z : int; column : int; row : int }

let compare_address a b =
  match Int.compare a.z b.z with
  | 0 -> (
      match Int.compare a.row b.row with
      | 0 -> Int.compare a.column b.column
      | order -> order)
  | order -> order

module Addresses = Hashtbl.Make (struct
  type t = address

  let equal a b = compare_address a b = 0
  let hash { z; column; row } = (((z * 31) + column) * 65599) + row
end)

(* A tile's width, in points. *)
let tile = 512.
let least = 1.5
let most = 18.

(* The closest there are. *)
let deepest = 14
let world { zoom; _ } = tile *. Float.pow 2. zoom
let pi = Float.pi

let at ~latitude ~longitude ~zoom =
  let limit = 85.05 in
  let latitude = Float.max (-.limit) (Float.min limit latitude) *. pi /. 180. in
  {
    x = (longitude +. 180.) /. 360.;
    y = (1. -. (Float.asinh (Float.tan latitude) /. pi)) /. 2.;
    zoom;
  }

let longitude { x; _ } = (x *. 360.) -. 180.

let latitude { y; _ } =
  Float.atan (Float.sinh (pi *. (1. -. (2. *. y)))) *. 180. /. pi

let point t ~width ~height ~x ~y =
  let world = world t in
  ( (width /. 2.) +. ((x -. t.x) *. world),
    (height /. 2.) +. ((y -. t.y) *. world) )

let place t ~width ~height ~x ~y =
  let world = world t in
  ( t.x +. ((x -. (width /. 2.)) /. world),
    t.y +. ((y -. (height /. 2.)) /. world) )

let within_world n = Float.max 0. (Float.min 1. n)

let pan t ~x ~y =
  let world = world t in
  {
    t with
    x = within_world (t.x -. (x /. world));
    y = within_world (t.y -. (y /. world));
  }

let zoom_at t ~width ~height ~x ~y zoom =
  let place_x, place_y = place t ~width ~height ~x ~y in
  let zoom = Float.max least (Float.min most zoom) in
  let world = world { t with zoom } in
  {
    x = within_world (place_x -. ((x -. (width /. 2.)) /. world));
    y = within_world (place_y -. ((y -. (height /. 2.)) /. world));
    zoom;
  }

let tiles t ~width ~height =
  let z = Int.max 0 (Int.min deepest (Float.to_int (t.zoom +. 0.0001))) in
  let count = 1 lsl z in
  let on_grid place = Float.floor (place *. Float.of_int count) in
  let left, top = place t ~width ~height ~x:0. ~y:0. in
  let right, bottom = place t ~width ~height ~x:width ~y:height in
  let range from upto =
    let from = Int.max 0 (Float.to_int (on_grid from)) in
    let upto = Int.min (count - 1) (Float.to_int (on_grid upto)) in
    List.init (Int.max 0 (upto - from + 1)) (fun i -> from + i)
  in
  let columns = range left right in
  let far { column; row; _ } =
    let off at middle =
      Float.of_int at +. 0.5 -. (middle *. Float.of_int count)
    in
    Float.hypot (off column t.x) (off row t.y)
  in
  List.concat_map
    (fun row -> List.map (fun column -> { z; column; row }) columns)
    (range top bottom)
  |> List.sort (fun a b -> Float.compare (far a) (far b))

let parent { z; column; row } =
  if z = 0 then None else Some { z = z - 1; column = column / 2; row = row / 2 }
