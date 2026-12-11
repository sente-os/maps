module Place = Places.Place
module Photon = Places.Photon

let bridge : Place.t =
  {
    name = "Tower Bridge";
    kind = "Attraction";
    where = "London";
    latitude = 51.5055;
    longitude = -0.0754;
    across = Some (-0.08, -0.07);
  }

let keeps () =
  let back place =
    match Place.of_text (Place.to_text place) with
    | Some p ->
        Alcotest.(check bool) "same" true (Place.same place p);
        Alcotest.(check string) "where" place.where p.where;
        Alcotest.(check bool)
          "across"
          (Option.is_some place.across)
          (Option.is_some p.across)
    | None -> Alcotest.fail "not read"
  in
  back bridge;
  back { bridge with across = None; where = "" };
  List.iter
    (fun text ->
      Alcotest.(check bool) text true (Option.is_none (Place.of_text text)))
    [ ""; "a\nb\nc"; "a\nb\nc\n1 2 3"; "a\nb\nc\n1 x 3 4"; "\nb\nc\n1 2 3 4" ]

let called () =
  Alcotest.(check bool) "any case" true (Place.called "BRIDGE" bridge);
  Alcotest.(check bool) "no" false (Place.called "tunnel" bridge)

let away () =
  let check says latitude longitude =
    Alcotest.(check string) says says (Place.away ~latitude ~longitude bridge)
  in
  check "0 m" 51.5055 (-0.0754);
  check "339 km" 48.8584 2.2945

let answers text f =
  match Photon.read text with
  | Ok places -> f places
  | Error `Unreadable -> Alcotest.fail "unreadable"

let reads () =
  answers
    {|{"features":[
       {"geometry":{"coordinates":[-0.1,51]},"properties":{"name":"A",
        "street":"High Street","housenumber":"3","city":"B","country":"C",
        "osm_value":"art_gallery","extent":[-1,52,1,50]}},
       {"geometry":{"coordinates":[-0.2,51.1]},"properties":{"name":"A",
        "street":"High Street","housenumber":"3","city":"B","country":"C"}},
       {"geometry":{},"properties":{"name":"nowhere"}},
       {"properties":{}}, 3]}|}
    (function
    | [ place ] ->
        Alcotest.(check string) "where" "3 High Street, B, C" place.where;
        Alcotest.(check string) "kind" "Art gallery" place.kind;
        Alcotest.(check bool) "across" true (Option.is_some place.across)
    | _ -> Alcotest.fail "not one place");
  answers "{}" (fun places ->
      Alcotest.(check int) "none" 0 (List.length places));
  match Photon.read "<html>" with
  | Error `Unreadable -> ()
  | Ok (_ : Place.t list) -> Alcotest.fail "read"

let asks () =
  Alcotest.(check string)
    "encoded"
    "https://photon.komoot.io/api/?q=caf%C3%A9%20%26&limit=12&lat=51.51&lon=-0.08"
    (Photon.search ~latitude:51.5055 ~longitude:(-0.0754) "caf\u{e9} &")

let () =
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "places"
    [
      ( "place",
        [ test "is kept" keeps; test "is called" called; test "is away" away ]
      );
      ("photon", [ test "reads" reads; test "asks" asks ]);
    ]
