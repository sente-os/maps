module Drawing = Guitype.Drawing
module Color = Guitype.Color
module Tile = Tiles.Tile
module Camera = Tiles.Camera

type t = {
  width : float;
  height : float;
  tiles : (Camera.address * Tile.t) list;
  place : Camera.address -> float -> float -> Drawing.point;
  said : (string, Drawing.point) Hashtbl.t;
  mutable shapes : unit Drawing.t list;
  mutable taken : Drawing.rect list;
  mutable spots : spot list;
}

and spot = {
  box : Drawing.rect;
  at : Drawing.point;
  feature : Tile.feature;
  text : string;
}

let make ~camera ~width ~height tiles =
  let world = Camera.world camera in
  let left = (camera.x *. world) -. (width /. 2.) in
  let top = (camera.y *. world) -. (height /. 2.) in
  let place ({ z; column; row } : Camera.address) x y : Drawing.point =
    let size = world /. Float.of_int (1 lsl z) in
    {
      x = ((Float.of_int column +. x) *. size) -. left;
      y = ((Float.of_int row +. y) *. size) -. top;
    }
  in
  {
    width;
    height;
    tiles;
    place;
    said = Hashtbl.create 64;
    shapes = [];
    taken = [];
    spots = [];
  }

let shapes t = List.rev t.shapes
let spots t = t.spots
let add t shape = t.shapes <- shape :: t.shapes

let color c : Drawing.color =
  Rgb
    (Color.rgb
       ~red:((c lsr 16) land 0xff)
       ~green:((c lsr 8) land 0xff)
       ~blue:(c land 0xff))

let fill t c =
  add t
    (Drawing.fill (color c)
       (Drawing.rounded
          { left = 0.; top = 0.; right = t.width; bottom = t.height }))

let each t layer f =
  List.iter
    (fun (address, tile) ->
      List.iter (f (t.place address)) (Tile.features tile layer))
    t.tiles

let length part = Array.length part / 2

(* Without the points too near the one before to be seen. *)
let placed place ~near part =
  let last = length part - 1 in
  let rec go i (before : Drawing.point) kept =
    if i > last then kept
    else
      let p : Drawing.point = place part.(2 * i) part.((2 * i) + 1) in
      if
        i = last
        || Float.abs (p.x -. before.x) +. Float.abs (p.y -. before.y) >= near
      then go (i + 1) p (p :: kept)
      else go (i + 1) before kept
  in
  if last < 0 then []
  else
    let first = place part.(0) part.(1) in
    List.rev (go 1 first [ first ])

let is_seen t ~pad (points : Drawing.point list) =
  let least f = List.fold_left (fun n p -> Float.min n (f p)) Float.infinity in
  let most f =
    List.fold_left (fun n p -> Float.max n (f p)) Float.neg_infinity
  in
  let x (p : Drawing.point) = p.x and y (p : Drawing.point) = p.y in
  most x points > -.pad
  && least x points < t.width +. pad
  && most y points > -.pad
  && least y points < t.height +. pad

let steps = function
  | [] -> []
  | first :: rest ->
      Drawing.Move_to first :: List.map (fun p -> Drawing.Line_to p) rest

(* As many points as Haiku draws in one shape without trouble: more are
   another, over it. *)
let full = 1000

type path = {
  mutable path : Drawing.step list; (* last first *)
  mutable count : int;
  draw : Drawing.path -> unit;
}

let path draw = { path = []; count = 0; draw }

let flush p =
  if p.count > 0 then p.draw (List.rev p.path);
  p.path <- [];
  p.count <- 0

let extend p steps =
  List.iter
    (fun step ->
      p.path <- step :: p.path;
      p.count <- p.count + 1)
    steps

(* Positive one way round, negative the other. *)
let turn part =
  let last = length part - 1 in
  let sum = ref 0. in
  for i = 0 to last - 1 do
    sum :=
      !sum
      +. (part.(2 * i) *. part.((2 * i) + 3))
      -. (part.((2 * i) + 2) *. part.((2 * i) + 1))
  done;
  !sum

let area t ?edge layer c picked =
  let draw path =
    add t (Drawing.fill (color c) path);
    Option.iter
      (fun edge -> add t (Drawing.stroke (color edge) ~width:0.5 path))
      edge
  in
  let p = path draw in
  let polygon place rings =
    let rings = List.map (placed place ~near:0.7) rings in
    match rings with
    | outer :: _ when is_seen t ~pad:2. outer ->
        if p.count > full then flush p;
        List.iter
          (fun ring ->
            if List.compare_length_with ring 4 >= 0 then
              extend p (steps ring @ [ Drawing.Close ]))
          rings
    | _ :: _ | [] -> ()
  in
  each t layer (fun place feature ->
      match feature.kind with
      | Area when picked feature ->
          (* A ring that goes round as the first does begins another polygon,
             and one the other way is a hole in it. *)
          let first =
            match feature.parts with part :: _ -> turn part | [] -> 0.
          in
          let last =
            List.fold_left
              (fun rings part ->
                if turn part *. first > 0. then (
                  polygon place (List.rev rings);
                  [ part ])
                else part :: rings)
              [] feature.parts
          in
          polygon place (List.rev last)
      | Area | Line | Point -> ());
  flush p

let between (a : Drawing.point) (b : Drawing.point) part : Drawing.point =
  { x = a.x +. ((b.x -. a.x) *. part); y = a.y +. ((b.y -. a.y) *. part) }

let apart (a : Drawing.point) (b : Drawing.point) =
  Float.hypot (b.x -. a.x) (b.y -. a.y)

let dashed ~dash points =
  let rec go (from : Drawing.point) ~on ~left drawn = function
    | [] -> drawn
    | next :: rest as points ->
        let length = apart from next in
        let step p =
          if on then Drawing.Line_to p :: drawn else Drawing.Move_to p :: drawn
        in
        if length > left then
          let p = between from next (left /. length) in
          go p ~on:(not on) ~left:dash (step p) points
        else
          go next ~on ~left:(left -. length)
            (if on then step next else drawn)
            rest
  in
  match points with
  | [] -> []
  | first :: rest ->
      List.rev (go first ~on:true ~left:dash [ Drawing.Move_to first ] rest)

let line t ?dash layer c ~width picked =
  let ends : Drawing.ends = match dash with None -> Round | Some _ -> Flat in
  let p =
    path (fun path -> add t (Drawing.stroke ~ends (color c) ~width path))
  in
  each t layer (fun place feature ->
      match feature.kind with
      | (Line | Area) when picked feature ->
          List.iter
            (fun part ->
              let points = placed place ~near:0.6 part in
              if is_seen t ~pad:width points then (
                extend p
                  (match dash with
                  | None -> steps points
                  | Some dash -> dashed ~dash points);
                if p.count > full then flush p))
            feature.parts
      | Line | Area | Point -> ());
  flush p

type face = { size : float; bold : bool; italic : bool; ink : int; paper : int }

let points t layer =
  let shown = ref [] in
  each t layer (fun place feature ->
      match (feature.kind, feature.parts) with
      | Point, [| x; y |] :: _
      (* The tile's own: a neighbour's is the neighbour's to name. *)
        when x >= 0. && y >= 0. && x < 1. && y < 1. ->
          let p = place x y in
          if p.x > 0. && p.y > 0. && p.x < t.width && p.y < t.height then
            shown := (feature, p) :: !shown
      | (Point | Line | Area), _ -> ());
  List.rev !shown

let paths t layer =
  let shown = ref [] in
  each t layer (fun place feature ->
      match feature.kind with
      | Line ->
          List.iter
            (fun part ->
              match placed place ~near:2. part with
              | _ :: _ :: _ as points when is_seen t ~pad:0. points ->
                  shown := (feature, Array.of_list points) :: !shown
              | _ -> ())
            feature.parts
      | Point | Area -> ());
  List.rev !shown

let once t name p ~far =
  let is_near = List.exists (fun other -> apart other p < far) in
  (not (is_near (Hashtbl.find_all t.said name)))
  &&
  (Hashtbl.add t.said name p;
   true)

let again t name = Hashtbl.remove t.said name

let cross (a : Drawing.rect) (b : Drawing.rect) =
  a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom

let has_room t (r : Drawing.rect) =
  r.left > 2. && r.top > 2.
  && r.right < t.width -. 2.
  && r.bottom < t.height -. 2.
  && not (List.exists (cross r) t.taken)

(* What the paper under a name is drawn as: the name itself, all round it. *)
let halo ~radius ~times (p : Drawing.point) =
  List.init times (fun i : Drawing.point ->
      let angle = 2. *. Float.pi *. Float.of_int i /. Float.of_int times in
      {
        x = p.x +. (Float.cos angle *. radius);
        y = p.y +. (Float.sin angle *. radius);
      })

let write ?angle ?align { size; bold; italic; _ } c p text =
  let face : Drawing.face = if italic then Italic else Regular in
  Drawing.text ?angle ?align ~bold ~face (color c) ~size p text

let text_width { size; bold; italic; _ } text =
  let face : Drawing.face = if italic then Italic else Regular in
  Drawing.text_width ~bold ~face ~size text

let lines face text =
  let widest = face.size *. 8.5 in
  let rec go line = function
    | [] -> [ line ]
    | word :: rest ->
        let longer = line ^ " " ^ word in
        if text_width face longer > widest then line :: go word rest
        else go longer rest
  in
  match String.split_on_char ' ' text with
  | [] -> []
  | word :: rest -> go word rest

let name t face ?(pad = 6.) ?dot ?feature (p : Drawing.point) text =
  let lines = lines face text in
  let width =
    List.fold_left (fun w line -> Float.max w (text_width face line)) 0. lines
  in
  let line = face.size *. 1.12 in
  let height = line *. Float.of_int (List.length lines) in
  let top =
    match dot with None -> p.y -. (height /. 2.) | Some _ -> p.y +. 6.
  in
  let room : Drawing.rect =
    {
      left = p.x -. (width /. 2.) -. pad;
      top = (match dot with None -> top | Some _ -> p.y -. 5.) -. (pad *. 0.6);
      right = p.x +. (width /. 2.) +. pad;
      bottom = top +. height +. (pad *. 0.6);
    }
  in
  has_room t room
  &&
  (t.taken <- room :: t.taken;
   Option.iter
     (fun feature ->
       t.spots <- { box = room; at = p; feature; text } :: t.spots)
     feature;
   let each f =
     List.iteri
       (fun i text ->
         f text { p with Drawing.y = top +. (line *. (Float.of_int i +. 0.55)) })
       lines
   in
   let write c p text = add t (write ~align:Center face c p text) in
   each (fun text p ->
       List.iter
         (fun p -> write face.paper p text)
         (halo ~radius:1.25 ~times:12 p));
   each (fun text p -> write face.ink p text);
   Option.iter
     (fun c ->
       add t (Drawing.fill (color face.paper) (Drawing.circle p ~radius:4.6));
       add t (Drawing.fill (color c) (Drawing.circle p ~radius:3.4)))
     dot;
   true)

let letters text =
  let rec go i =
    if i >= String.length text then []
    else
      let length = Uchar.utf_decode_length (String.get_utf_8_uchar text i) in
      String.sub text i length :: go (i + length)
  in
  go 0

(* The point so far along, and which way it goes there. *)
let rec along_from points i distance =
  let a = points.(i) and b = points.(i + 1) in
  let length = apart a b in
  if distance <= length || i + 2 = Array.length points then
    let part = if length > 0. then distance /. length else 0. in
    between a b part
  else along_from points (i + 1) (distance -. length)

let bend a b =
  Float.abs (Float.rem (a -. b +. (5. *. Float.pi)) (2. *. Float.pi) -. Float.pi)

let along t face points text =
  let total = ref 0. in
  for i = 0 to Array.length points - 2 do
    total := !total +. apart points.(i) points.(i + 1)
  done;
  let letters = List.map (fun l -> (l, text_width face l)) (letters text) in
  let width = List.fold_left (fun w (_, width) -> w +. width) 0. letters in
  let start = (!total -. width) /. 2. in
  start >= 4.
  &&
  let points =
    let first = along_from points 0 start in
    let last = along_from points 0 (start +. width) in
    if last.x >= first.x then points
    else
      let last = Array.length points - 1 in
      Array.init (last + 1) (fun i -> points.(last - i))
  in
  let radius = face.size *. 0.62 in
  let box (p : Drawing.point) : Drawing.rect =
    {
      left = p.x -. radius;
      top = p.y -. radius;
      right = p.x +. radius;
      bottom = p.y +. radius;
    }
  in
  let rec place distance before first placed = function
    | [] -> Some placed
    | (letter, width) :: rest ->
        let p = along_from points 0 distance in
        let q = along_from points 0 (distance +. Float.max width 1.) in
        let angle = Float.atan2 (q.y -. p.y) (q.x -. p.x) in
        let before = Option.value before ~default:angle in
        let first = Option.value first ~default:angle in
        if bend angle before > 0.5 || bend angle first > 1.2 then None
        else if not (has_room t (box p)) then None
        else
          place (distance +. width) (Some angle) (Some first)
            ((letter, p, angle) :: placed)
            rest
  in
  match place start None None [] letters with
  | None -> false
  | Some letters ->
      t.taken <- List.map (fun (_, p, _) -> box p) letters @ t.taken;
      let write c p angle letter = add t (write ~angle face c p letter) in
      List.iter
        (fun (letter, p, angle) ->
          List.iter
            (fun p -> write face.paper p angle letter)
            (halo ~radius:1.2 ~times:8 p))
        letters;
      List.iter
        (fun (letter, p, angle) -> write face.ink p angle letter)
        letters;
      true
