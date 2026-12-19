module Place = Places.Place
module Photon = Places.Photon
module Osm = Places.Osm

let bridge : Place.t =
  {
    name = "Tower Bridge";
    kind = "Attraction";
    where = "London";
    latitude = 51.5055;
    longitude = -0.0754;
    across = Some (-0.08, -0.07);
    osm = "way/4256246";
  }

let keeps () =
  let back place =
    match Place.of_text (Place.to_text place) with
    | Some p ->
        Alcotest.(check bool) "same" true (Place.same place p);
        Alcotest.(check string) "where" place.where p.where;
        Alcotest.(check string) "osm" place.osm p.osm;
        Alcotest.(check bool)
          "across"
          (Option.is_some place.across)
          (Option.is_some p.across)
    | None -> Alcotest.fail "not read"
  in
  let back place =
    back place;
    let attributes = Place.to_attributes place in
    Alcotest.(check bool)
      "by attributes" true
      (Option.equal ( = ) (Some place)
         (Place.of_attributes (fun name -> List.assoc_opt name attributes)))
  in
  Alcotest.(check bool)
    "no place" true
    (Option.is_none (Place.of_attributes (fun _ -> None)));
  back bridge;
  back { bridge with across = None; where = ""; osm = "" };
  (* As Maps kept it before it knew elements. *)
  Alcotest.(check (option string))
    "older" (Some "")
    (Option.map
       (fun (p : Place.t) -> p.osm)
       (Place.of_text "A\nB\nC\n1 2 0 0\n"));
  List.iter
    (fun text ->
      Alcotest.(check bool) text true (Option.is_none (Place.of_text text)))
    [ ""; "a\nb\nc"; "a\nb\nc\n1 2 3"; "a\nb\nc\n1 x 3 4"; "\nb\nc\n1 2 3 4" ]

(* Tower Gateway's railway and its station are a few steps apart. *)
let same () =
  let gateway : Place.t =
    {
      bridge with
      name = "Tower Gateway";
      kind = "Railway";
      latitude = 51.5105;
      longitude = -0.0745;
    }
  in
  let station = { gateway with kind = "Station"; latitude = 51.5108 } in
  Alcotest.(check bool) "itself" true (Place.same gateway gateway);
  Alcotest.(check bool)
    "nearby" true
    (Place.same gateway { gateway with latitude = 51.5106 });
  Alcotest.(check bool) "another kind" false (Place.same gateway station)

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

let numbers () =
  Alcotest.(check string) "node" "node/12866448583" (Osm.of_id 128664485831);
  Alcotest.(check string) "way" "way/7" (Osm.of_id 72);
  Alcotest.(check string) "none" "" (Osm.of_id 0);
  Alcotest.(check string) "not one" "" (Osm.of_id 75)

let details () =
  match
    Osm.read
      {|{"elements":[{"type":"node","id":1,"tags":{"name":"Piccolino",
        "addr:housenumber":"9","addr:street":"Prorizna Street",
        "addr:city":"Kyiv","addr:postcode":"01001",
        "opening_hours":"Mo-Fr 09:00-22:00; Sa,Su 10:00-23:00",
        "contact:phone":"+380 44 000 0000","website":"https://example.org",
        "cuisine":"italian;pizza","wheelchair":"limited",
        "internet_access":"wlan","outdoor_seating":"yes"}}]}|}
  with
  | Ok d ->
      Alcotest.(check string)
        "address" "9 Prorizna Street, Kyiv 01001" d.address;
      Alcotest.(check (list string))
        "hours"
        [ "Mo-Fr 09:00-22:00"; "Sa,Su 10:00-23:00" ]
        d.hours;
      Alcotest.(check string) "phone" "+380 44 000 0000" d.phone;
      Alcotest.(check string) "website" "https://example.org" d.website;
      Alcotest.(check (list string))
        "facts"
        [
          "Italian, pizza";
          "Limited wheelchair access";
          "Wi-Fi";
          "Outdoor seating";
        ]
        d.facts
  | Error `Unreadable -> Alcotest.fail "unreadable"

let bare () =
  match Osm.read {|{"elements":[{"type":"way","id":2}]}|} with
  | Ok d -> Alcotest.(check bool) "empty" true (Osm.is_empty d)
  | Error `Unreadable -> Alcotest.fail "unreadable"

let () =
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "places"
    [
      ( "place",
        [
          test "is kept" keeps;
          test "is one" same;
          test "is called" called;
          test "is away" away;
        ] );
      ("photon", [ test "reads" reads; test "asks" asks ]);
      ( "osm",
        [
          test "numbers elements" numbers;
          test "reads details" details;
          test "reads a bare one" bare;
        ] );
    ]
