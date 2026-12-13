type details = {
  address : string;
  hours : string list;
  phone : string;
  website : string;
  email : string;
  facts : string list;
  description : string;
}

type error = [ `Unreadable ]

let address element =
  Printf.sprintf "https://api.openstreetmap.org/api/0.6/%s.json" element

let of_id id =
  if id < 10 then ""
  else
    match id mod 10 with
    | 1 -> Printf.sprintf "node/%d" (id / 10)
    | 2 -> Printf.sprintf "way/%d" (id / 10)
    | 3 -> Printf.sprintf "relation/%d" (id / 10)
    | _ -> ""

module Json = Yojson.Safe

let said = function
  | "" -> ""
  | text ->
      String.capitalize_ascii (String.map (function '_' -> ' ' | c -> c) text)

(* A list in a tag, [italian;pizza], said as a person would. *)
let listed text =
  match
    List.filter
      (fun part -> not (String.equal part ""))
      (List.map String.trim (String.split_on_char ';' text))
  with
  | [] -> ""
  | first :: rest ->
      String.concat ", "
        (said first
        :: List.map (String.map (function '_' -> ' ' | c -> c)) rest)

let of_tags tag =
  let first keys =
    List.fold_left
      (fun found key -> if String.equal found "" then tag key else found)
      "" keys
  in
  let join parts =
    String.concat " " (List.filter (fun p -> not (String.equal p "")) parts)
  in
  let street =
    match (tag "addr:housenumber", first [ "addr:street"; "addr:place" ]) with
    | _, "" -> ""
    | "", street -> street
    | number, street -> number ^ " " ^ street
  in
  let address =
    match (street, join [ tag "addr:city"; tag "addr:postcode" ]) with
    | "", _ -> ""
    | street, "" -> street
    | street, city -> street ^ ", " ^ city
  in
  let yes key fact = if String.equal (tag key) "yes" then fact else "" in
  let facts =
    [
      listed (tag "cuisine");
      (match tag "wheelchair" with
      | "yes" | "designated" -> "Wheelchair access"
      | "limited" -> "Limited wheelchair access"
      | "no" -> "No wheelchair access"
      | _ -> "");
      (match tag "internet_access" with
      | "wlan" | "yes" | "wifi" -> "Wi-Fi"
      | _ -> "");
      yes "outdoor_seating" "Outdoor seating";
      yes "takeaway" "Takeaway";
      yes "delivery" "Delivery";
    ]
  in
  {
    address;
    hours =
      List.filter
        (fun rule -> not (String.equal rule ""))
        (List.map String.trim (String.split_on_char ';' (tag "opening_hours")));
    phone = first [ "phone"; "contact:phone" ];
    website = first [ "website"; "contact:website"; "url" ];
    email = first [ "email"; "contact:email" ];
    facts = List.filter (fun fact -> not (String.equal fact "")) facts;
    description = tag "description";
  }

let read answer =
  match Json.from_string answer with
  | exception Yojson.Json_error _ -> Error `Unreadable
  | `Assoc fields -> (
      match List.assoc_opt "elements" fields with
      | Some (`List (`Assoc element :: _)) ->
          let tags =
            match List.assoc_opt "tags" element with
            | Some (`Assoc tags) -> tags
            | _ -> []
          in
          let tag key =
            match List.assoc_opt key tags with
            | Some (`String value) -> value
            | _ -> ""
          in
          Ok (of_tags tag)
      | _ -> Error `Unreadable)
  | _ -> Error `Unreadable

let is_empty d =
  String.equal d.address "" && List.is_empty d.hours && String.equal d.phone ""
  && String.equal d.website "" && String.equal d.email ""
  && List.is_empty d.facts
  && String.equal d.description ""
