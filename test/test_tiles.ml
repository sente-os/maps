module Tile = Tiles.Tile
module Camera = Tiles.Camera

let london = lazy (In_channel.with_open_bin "london.pbf" In_channel.input_all)

let reads () =
  match Tile.of_string (Lazy.force london) with
  | Error `Damaged -> Alcotest.fail "damaged"
  | Ok tile ->
      let names =
        List.map (Tile.tag "name") (Tile.features tile "transportation_name")
      in
      Alcotest.(check bool) "a street" true (List.mem "Bermondsey Street" names);
      Alcotest.(check int)
        "no such layer" 0
        (List.length (Tile.features tile "nothing"))

let empty () =
  match Tile.of_string "" with
  | Ok tile ->
      Alcotest.(check int)
        "nothing" 0
        (List.length (Tile.features tile "water"))
  | Error `Damaged -> Alcotest.fail "damaged"

(* Cut or changed anywhere, it is read or refused, and never raises. *)
let damaged () =
  let whole = Lazy.force london in
  let length = String.length whole in
  let refused = ref 0 in
  let read bytes =
    match Tile.of_string bytes with
    | Ok (_ : Tile.t) -> ()
    | Error `Damaged -> incr refused
  in
  for i = 1 to 40 do
    read (String.sub whole 0 (i * length / 41));
    let bytes = Bytes.of_string whole in
    Bytes.set bytes (i * length / 41) '\xff';
    read (Bytes.unsafe_to_string bytes)
  done;
  Alcotest.(check bool) "some refused" true (!refused > 0)

let near = Alcotest.float 0.0001

let there_and_back () =
  let camera = Camera.at ~latitude:51.5 ~longitude:(-0.12) ~zoom:15.3 in
  Alcotest.check near "latitude" 51.5 (Camera.latitude camera);
  Alcotest.check near "longitude" (-0.12) (Camera.longitude camera);
  let x, y = Camera.place camera ~width:900. ~height:600. ~x:120. ~y:77. in
  let x, y = Camera.point camera ~width:900. ~height:600. ~x ~y in
  Alcotest.check near "x" 120. x;
  Alcotest.check near "y" 77. y

let zooms_about_a_point () =
  let camera = Camera.at ~latitude:51.5 ~longitude:(-0.12) ~zoom:12. in
  let place camera =
    Camera.place camera ~width:900. ~height:600. ~x:120. ~y:77.
  in
  let zoomed =
    Camera.zoom_at camera ~width:900. ~height:600. ~x:120. ~y:77. 14.5
  in
  let x, y = place camera and x', y' = place zoomed in
  Alcotest.(check (float 1e-9)) "x" x x';
  Alcotest.(check (float 1e-9)) "y" y y'

let covers () =
  let world : Camera.t = { x = 0.5; y = 0.5; zoom = Camera.least } in
  let tiles = Camera.tiles world ~width:4000. ~height:4000. in
  Alcotest.(check int) "the whole world, once" 4 (List.length tiles);
  let deep = { world with zoom = Camera.most } in
  Alcotest.(check bool)
    "none deeper than there are" true
    (List.for_all
       (fun ({ z; _ } : Camera.address) -> z = 14)
       (Camera.tiles deep ~width:900. ~height:600.))

let () =
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "tiles"
    [
      ( "tile",
        [
          test "reads one" reads;
          test "reads an empty one" empty;
          test "refuses a damaged one" damaged;
        ] );
      ( "camera",
        [
          test "goes there and back" there_and_back;
          test "zooms about a point" zooms_about_a_point;
          test "knows its tiles" covers;
        ] );
    ]
