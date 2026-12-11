(* Places one above another, as Spotty shows what it finds. *)

module R = Guitype.Reactive
module Drawing = Guitype.Drawing
module Place = Places.Place

type row =
  | Heading of string
  | Note of string
  | Found of { place : Place.t; is_favorite : bool; away : string }

let places rows =
  List.filter_map
    (function Found { place; _ } -> Some place | Heading _ | Note _ -> None)
    rows

let row_height em = function
  | Heading _ -> Float.round (em *. 2.)
  | Note _ | Found _ -> Float.round (em *. 3.4)

let height rows =
  let em = Drawing.font_size () in
  List.fold_left (fun h row -> h +. row_height em row) 0. rows

let muted : Drawing.color = Mixed (Document_text, Document, 0.4)

let draw_found ~em ~selected ~top ~width (place : Place.t) ~is_favorite ~away =
  let middle = top +. (em *. 1.7) in
  let at x y : Drawing.point = { x; y } in
  let left = em *. 2.9 and right = width -. em in
  let small = em *. 0.9 in
  let within = right -. left -. Drawing.text_width ~size:small away -. em in
  let detail =
    String.concat " \u{b7} "
      (List.filter
         (fun part -> not (String.equal part ""))
         [ place.kind; place.where ])
  in
  let bottom = top +. row_height em (Note "") in
  (if selected then
     [
       Drawing.stroke Link ~width:(em /. 8.)
         (Drawing.rounded ~radius:(em *. 0.4)
            {
              left = 2.;
              top = top +. 1.5;
              right = width -. 2.;
              bottom = bottom -. 1.5;
            });
     ]
   else [])
  @ (if is_favorite then Pin.star ~radius:(em *. 0.9) (at (em *. 1.5) middle)
     else
       Pin.draw ~height:(em *. 1.8) (Pin.color place.kind)
         (at (em *. 1.5) (middle +. (em *. 0.9))))
  @ [
      Drawing.text ~bold:selected ~within Document_text ~size:(em *. 1.1)
        (at left (top +. (em *. 1.15)))
        place.name;
      Drawing.text ~align:Right muted ~size:small
        (at right (top +. (em *. 1.15)))
        away;
      Drawing.text ~within:(right -. left) muted ~size:small
        (at left (top +. (em *. 2.4)))
        detail;
      Drawing.area { left = 0.; top; right = width; bottom } place;
    ]

let draw ~rows ~is_selected ({ em; width; _ } : Drawing.size) =
  let row top row =
    let bottom = top +. row_height em row in
    let at y : Drawing.point = { x = em; y } in
    ( bottom,
      match row with
      | Heading text ->
          [
            Drawing.text ~bold:true muted ~size:(em *. 0.85)
              (at (top +. (em *. 1.15)))
              text;
          ]
      | Note text ->
          [ Drawing.text muted ~size:em (at (top +. (em *. 1.7))) text ]
      | Found { place; is_favorite; away } ->
          draw_found ~em ~selected:(is_selected place) ~top ~width place
            ~is_favorite ~away )
  in
  let (_ : float), drawn = List.fold_left_map row 0. rows in
  List.concat drawn

(* What is to be in sight: the selected row, and a heading over it. *)
let reach ~rows ~is_selected ({ em; width; _ } : Drawing.size) =
  let rec find top heading = function
    | [] -> None
    | row :: rest -> (
        let bottom = top +. row_height em row in
        match row with
        | Found { place; _ } when is_selected place ->
            Some
              ({
                 left = 0.;
                 top = Option.value heading ~default:top;
                 right = width;
                 bottom;
               }
                : Drawing.rect)
        | Found _ | Note _ -> find bottom None rest
        | Heading _ -> find bottom (Some top) rest)
  in
  find 0. None rows

let make ~rows ~is_selected ~on_open =
  Guitype.Canvas.make ~width:(Const 8.)
    ~height:
      (Const (fun ({ em; _ } : Drawing.size) -> height (R.get rows) /. em))
    ~draw:(Const (fun size -> draw ~rows:(R.get rows) ~is_selected size))
    ~visible:(Const (fun size -> reach ~rows:(R.get rows) ~is_selected size))
    ~on_press:on_open ()
