(* https://github.com/mapbox/vector-tile-spec, version 2.1. *)

type feature = {
  id : int;
  kind : int;
  tags : (string * string) list;
  parts : (float * float) list list;
}

let point ?(id = 0) tags place = { id; kind = 1; tags; parts = [ [ place ] ] }
let line tags places = { id = 0; kind = 2; tags; parts = [ places ] }
let area tags parts = { id = 0; kind = 3; tags; parts }
let extent = 4096

let rec varint n =
  if n < 0x80 then String.make 1 (Char.chr n)
  else String.make 1 (Char.chr (0x80 lor (n land 0x7f))) ^ varint (n lsr 7)

let number field n = varint (field lsl 3) ^ varint n

let bytes field text =
  varint ((field lsl 3) lor 2) ^ varint (String.length text) ^ text

let packed field numbers = bytes field (String.concat "" numbers)
let signed n = varint ((n lsl 1) lxor (n asr (Sys.int_size - 1)))
let command what count = varint ((count lsl 3) lor what)

let shape { kind; parts; _ } =
  let last = ref (0, 0) in
  let step (x, y) =
    let on_grid n = Float.to_int (Float.round (n *. Float.of_int extent)) in
    let x, y = (on_grid x, on_grid y) and from_x, from_y = !last in
    last := (x, y);
    signed (x - from_x) ^ signed (y - from_y)
  in
  List.concat_map
    (function
      | [] -> []
      | first :: rest ->
          let moved = [ command 1 1; step first ] in
          let drawn =
            match rest with
            | [] -> []
            | rest -> command 2 (List.length rest) :: List.map step rest
          in
          moved @ drawn @ if kind = 3 then [ command 7 1 ] else [])
    parts

(* Each tag's key and value is its own: a tile may say one twice. *)
let layer (name, features) =
  let tags = List.concat_map (fun { tags; _ } -> tags) features in
  let (_ : int), features =
    List.fold_left_map
      (fun first feature ->
        let pairs =
          List.concat
            (List.mapi
               (fun i _ -> [ varint (first + i); varint (first + i) ])
               feature.tags)
        in
        ( first + List.length feature.tags,
          bytes 2
            (number 1 feature.id ^ packed 2 pairs ^ number 3 feature.kind
            ^ packed 4 (shape feature)) ))
      0 features
  in
  bytes 3
    (String.concat ""
       ((bytes 1 name :: features)
       @ List.map (fun (key, _) -> bytes 3 key) tags
       @ List.map (fun (_, value) -> bytes 4 (bytes 1 value)) tags
       @ [ number 5 extent ]))

let to_string layers = String.concat "" (List.map layer layers)

let make layers =
  match Tiles.Tile.of_string (to_string layers) with
  | Ok tile -> tile
  | Error `Damaged -> Alcotest.fail "the test's own tile is damaged"
