(* The map as a picture, larger than the window all round, drawn anew when it
   comes to rest and moved and stretched until then. *)

module R = Guitype.Reactive
module Camera = Tiles.Camera
module Tile = Tiles.Tile
module Addresses = Camera.Addresses

type shown = {
  picture : Guitype.Picture.t;
  spots : Style.Map_style.spot list;
  from : Camera.t;
  width : float;
  height : float;
}

(* The place named at a point of a view of [camera], and where in the world
   it is: the name under it, or the dot nearest it. *)
let spot_at shown ~camera ~width ~height (at : Guitype.Drawing.point) =
  let x, y = Camera.place camera ~width ~height ~x:at.x ~y:at.y in
  let x, y =
    Camera.point shown.from ~width:shown.width ~height:shown.height ~x ~y
  in
  let near = 4. in
  let under ({ box; _ } : Style.Map_style.spot) =
    x >= box.left -. near
    && x <= box.right +. near
    && y >= box.top -. near
    && y <= box.bottom +. near
  in
  let away ({ at; _ } : Style.Map_style.spot) =
    Float.hypot (at.x -. x) (at.y -. y)
  in
  match
    List.sort
      (fun a b -> Float.compare (away a) (away b))
      (List.filter under shown.spots)
  with
  | [] -> None
  | spot :: _ ->
      let x, y =
        Camera.place shown.from ~width:shown.width ~height:shown.height
          ~x:spot.at.x ~y:spot.at.y
      in
      let there : Camera.t = { x; y; zoom = 0. } in
      Some (spot, Camera.latitude there, Camera.longitude there)

(* Round the window, for a drag to bring in. *)
let margin = 160.

(* How long a picture waits for the tiles it lacks. *)
let patience = Mtime.Span.(1500 * ms)
let downloads = 4
let most_read = 80

type t = {
  store : Store.t;
  domains : Eio.Domain_manager.ty Eio.Resource.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  sw : Eio.Switch.t;
  language : string;
  camera : Camera.t R.accessor;
  shown : shown option R.accessor;
  show : shown option R.setter;
  offline : bool R.accessor;
  set_offline : bool R.setter;
  read : Tile.t Addresses.t;
  fetching : unit Addresses.t;
  slots : Eio.Semaphore.t;
  happened : Eio.Condition.t;
  mutable address : string option;
  mutable lacking : Camera.address list; (* in the picture shown *)
  mutable size : float * float;
  mutable asked : int;
  mutable retrying : bool; (* whether it waits to ask again *)
}

let shown t = t.shown
let offline t = t.offline

let redraw t =
  t.asked <- t.asked + 1;
  Eio.Condition.broadcast t.happened

let resize t width height =
  let w, h = t.size in
  if not (Float.equal w width && Float.equal h height) then (
    t.size <- (width, height);
    redraw t)

let path t = Store.tile_file t.store
let retry = Mtime.Span.(15 * s)

(* What the picture lacks is asked for again, once for all of it. *)
let ask_again_later t =
  if not t.retrying then (
    t.retrying <- true;
    Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
        Eio.Time.Mono.sleep_span t.mono_clock retry;
        t.retrying <- false;
        if not (List.is_empty t.lacking) then redraw t;
        `Stop_daemon))

let fetch t address =
  if not (Addresses.mem t.fetching address) then
    Option.iter
      (fun template ->
        Addresses.replace t.fetching address ();
        Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
            Eio.Semaphore.acquire t.slots;
            let result =
              Fun.protect
                ~finally:(fun () -> Eio.Semaphore.release t.slots)
                (fun () ->
                  Store.fetch t.store
                    ~url:(Store.tile_url template address)
                    (path t address))
            in
            Addresses.remove t.fetching address;
            R.set t.set_offline (Result.is_error result);
            if Result.is_error result then ask_again_later t;
            if
              Result.is_ok result
              && Addresses.length t.fetching = 0
              && not (List.is_empty t.lacking)
            then redraw t
            else Eio.Condition.broadcast t.happened;
            `Stop_daemon))
      t.address

let is_kept t address =
  Addresses.mem t.read address || Sys.file_exists (path t address)

(* What stands in for a tile there is not: a larger one it is in. *)
let rec nearest t address =
  if is_kept t address then Some address
  else Option.bind (Camera.parent address) (nearest t)

(* On another domain: reading tiles and placing names takes a while. *)
let draw t (camera : Camera.t) width height =
  let wanted = Camera.tiles camera ~width ~height in
  t.lacking <- List.filter (fun a -> not (is_kept t a)) wanted;
  let used =
    List.sort_uniq Camera.compare_address (List.filter_map (nearest t) wanted)
  in
  let sources =
    List.map
      (fun address ->
        match Addresses.find_opt t.read address with
        | Some tile -> (address, Either.Left tile)
        | None -> (address, Either.Right (path t address)))
      used
  in
  let language = t.language in
  let tiles, (picture, spots) =
    Eio.Domain_manager.run t.domains (fun () ->
        let tiles =
          List.filter_map
            (fun (address, source) ->
              match source with
              | Either.Left tile -> Some (address, tile)
              | Either.Right path -> (
                  match Option.map Tile.of_string (Store.read path) with
                  | Some (Ok tile) ->
                      Store.touch path;
                      Some (address, tile)
                  | Some (Error `Damaged) ->
                      Store.remove path;
                      None
                  | None -> None))
            sources
        in
        let drawing, spots =
          Style.Map_style.draw ~language ~camera ~width ~height tiles
        in
        (tiles, (Guitype.Canvas.picture ~width ~height drawing, spots)))
  in
  if Addresses.length t.read > most_read then Addresses.reset t.read;
  List.iter (fun (address, tile) -> Addresses.replace t.read address tile) tiles;
  R.set t.show (Some { picture; spots; from = camera; width; height })

let rec run t drawn =
  while t.asked = drawn do
    Eio.Condition.await_no_mutex t.happened
  done;
  let asked = t.asked in
  let camera = R.get t.camera and width, height = t.size in
  if width > 0. && height > 0. then (
    let width = Float.ceil (width +. (2. *. margin)) in
    let height = Float.ceil (height +. (2. *. margin)) in
    let wanted = Camera.tiles camera ~width ~height in
    List.iter (fun a -> if not (is_kept t a) then fetch t a) wanted;
    let is_waiting () =
      t.asked = asked && List.exists (Addresses.mem t.fetching) wanted
    in
    if is_waiting () then
      Eio.Fiber.first
        (fun () ->
          while is_waiting () do
            Eio.Condition.await_no_mutex t.happened
          done)
        (fun () -> Eio.Time.Mono.sleep_span t.mono_clock patience);
    if t.asked = asked then (
      draw t camera width height;
      Store.keep_view t.store camera));
  run t asked

let rec find_tiles t =
  t.address <- Store.tiles_address t.store;
  R.set t.set_offline (Option.is_none t.address);
  if Option.is_some t.address then redraw t
  else (
    Eio.Time.Mono.sleep_span t.mono_clock retry;
    find_tiles t)

let make ~sw ~domains ~mono_clock ~store ~language ~camera =
  let shown, show = R.create_signal ~equals:( == ) None in
  let offline, set_offline = R.create_signal false in
  let t =
    {
      store;
      domains :> Eio.Domain_manager.ty Eio.Resource.t;
      mono_clock :> Eio.Time.Mono.ty Eio.Resource.t;
      sw;
      language;
      camera;
      shown;
      show;
      offline;
      set_offline;
      read = Addresses.create most_read;
      fetching = Addresses.create 16;
      slots = Eio.Semaphore.make downloads;
      happened = Eio.Condition.create ();
      address = None;
      lacking = [];
      size = (0., 0.);
      asked = 0;
      retrying = false;
    }
  in
  (* On another domain, as there may be thousands of tiles to look at; and
     before any is drawn, as it takes the oldest away. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Domain_manager.run domains (fun () -> Store.prune store);
      Eio.Fiber.fork_daemon ~sw (fun () -> run t 0);
      find_tiles t;
      `Stop_daemon);
  t
