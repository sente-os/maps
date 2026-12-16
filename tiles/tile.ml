module Layers = Map.Make (String)

type kind = Point | Line | Area

type feature = {
  id : int;
  kind : kind;
  tags : (string * string) list;
  parts : float array list;
}

type t = feature list Layers.t
type error = [ `Damaged ]

let features t layer = Option.value (Layers.find_opt layer t) ~default:[]
let tag key { tags; _ } = Option.value (List.assoc_opt key tags) ~default:""

(* https://protobuf.dev/programming-guides/encoding, read in place. *)

exception Damaged

type reader = { bytes : string; mutable at : int; stop : int }

let more r = r.at < r.stop

let byte r =
  if not (more r) then raise Damaged;
  let byte = Char.code r.bytes.[r.at] in
  r.at <- r.at + 1;
  byte

let varint r =
  let rec read value shift =
    if shift > 63 then raise Damaged;
    let byte = byte r in
    (* OCaml's int has 63 bits: the last of a varint's 64 is let go. *)
    let bits = if shift < 63 then (byte land 0x7f) lsl shift else 0 in
    let value = value lor bits in
    if byte < 0x80 then value else read value (shift + 7)
  in
  read 0 0

let signed r =
  let n = varint r in
  (n lsr 1) lxor -(n land 1)

let inside r =
  let length = varint r in
  if length < 0 || length > r.stop - r.at then raise Damaged;
  let inside = { r with stop = r.at + length } in
  r.at <- r.at + length;
  inside

let text r =
  let { at; stop; _ } = inside r in
  String.sub r.bytes at (stop - at)

let skip r = function
  | 0 -> ignore (varint r : int)
  | 1 -> r.at <- r.at + 8
  | 2 -> ignore (inside r : reader)
  | 5 -> r.at <- r.at + 4
  | _ -> raise Damaged

let each_field r f =
  while more r do
    let header = varint r in
    f (header lsr 3) (header land 7)
  done

(* https://github.com/mapbox/vector-tile-spec, version 2.1. *)

let value r =
  let value = ref "" in
  each_field r (fun field wire ->
      match field with
      | 1 -> value := text r
      | 4 | 5 | 7 -> value := Int.to_string (varint r)
      | 6 -> value := Int.to_string (signed r)
      | _ -> skip r wire);
  !value

let parts ~extent r =
  let parts = ref [] and part = ref [] in
  let x = ref 0 and y = ref 0 in
  let finish () =
    (match !part with
    | [] -> ()
    | points ->
        let points = Array.of_list (List.rev points) in
        parts :=
          Array.init
            (2 * Array.length points)
            (fun i ->
              let x, y = points.(i / 2) in
              if i land 1 = 0 then x else y)
          :: !parts);
    part := []
  in
  while more r do
    let command = varint r in
    let count = command lsr 3 in
    match command land 7 with
    | (1 | 2) as command ->
        for _ = 1 to count do
          x := !x + signed r;
          y := !y + signed r;
          if command = 1 then finish ();
          part :=
            (Float.of_int !x /. extent, Float.of_int !y /. extent) :: !part
        done
    | 7 -> (
        match List.rev !part with
        | first :: _ -> part := first :: !part
        | [] -> ())
    | _ -> raise Damaged
  done;
  finish ();
  List.rev !parts

let feature ~keys ~values ~extent r =
  let tags = ref [] and kind = ref None and shape = ref None and id = ref 0 in
  each_field r (fun field wire ->
      match field with
      | 1 -> id := varint r
      | 2 ->
          let r = inside r in
          while more r do
            let key = varint r in
            let value = varint r in
            if
              key < 0
              || key >= Array.length keys
              || value < 0
              || value >= Array.length values
            then raise Damaged;
            tags := (keys.(key), values.(value)) :: !tags
          done
      | 3 -> (
          kind :=
            match varint r with
            | 1 -> Some Point
            | 2 -> Some Line
            | 3 -> Some Area
            | _ -> None)
      | 4 -> shape := Some (inside r)
      | _ -> skip r wire);
  match (!kind, !shape) with
  | Some kind, Some shape ->
      Some { id = !id; kind; tags = !tags; parts = parts ~extent shape }
  | _, None | None, _ -> None

let layer r =
  let name = ref "" and features = ref [] and extent = ref 4096 in
  let keys = ref [] and values = ref [] in
  each_field r (fun field wire ->
      match field with
      | 1 -> name := text r
      | 2 -> features := inside r :: !features
      | 3 -> keys := text r :: !keys
      | 4 -> values := value (inside r) :: !values
      | 5 -> extent := varint r
      | _ -> skip r wire);
  if !extent <= 0 then raise Damaged;
  let keys = Array.of_list (List.rev !keys) in
  let values = Array.of_list (List.rev !values) in
  let extent = Float.of_int !extent in
  (!name, List.filter_map (feature ~keys ~values ~extent) (List.rev !features))

let of_string bytes =
  let r = { bytes; at = 0; stop = String.length bytes } in
  let layers = ref Layers.empty in
  match
    each_field r (fun field wire ->
        match field with
        | 3 ->
            let name, features = layer (inside r) in
            layers := Layers.add name features !layers
        | _ -> skip r wire)
  with
  | () -> Ok !layers
  | exception Damaged -> Error `Damaged
