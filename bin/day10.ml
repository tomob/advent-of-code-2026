open Aoc_2026

type tile' = Wall' | Path' | PathRobot | PathShelter
type tile = Wall | Path

let tile_of_tile' = function Wall' -> Wall | _ -> Path

let tile'_of_string = function
  | '#' -> Wall'
  | '.' -> Path'
  | '@' -> PathRobot
  | 'S' -> PathShelter
  | c -> failwith (Printf.sprintf "Invalid map character %c" c)

let char_of_tile = function Wall -> '#' | Path -> '.'

type dsu_item = { parent : int; size : int }

type map = {
  grid : tile array array;
  max_x : int;
  max_y : int;
  robots : (int * int) list;
  shelters : (int * int) list;
  dsu : dsu_item array;
}

let grid_size map = (Array.length map.(0), Array.length map)

let empty_dsu max_x max_y =
  Array.init (max_y * max_x) (fun i -> { parent = i; size = 1 })

let rec dsu_find dsu i =
  if dsu.(i).parent = i then i else dsu_find dsu dsu.(i).parent

let lower_first dsu a b = if dsu.(a).size < dsu.(b).size then (b, a) else (a, b)

let dsu_union dsu a b =
  let rank_a = dsu_find dsu a in
  let rank_b = dsu_find dsu b in
  if rank_a <> rank_b then begin
    let rank_a, rank_b = lower_first dsu rank_a rank_b in
    dsu.(rank_b) <- { (dsu.(rank_b)) with parent = rank_a };
    dsu.(rank_a) <-
      { (dsu.(rank_a)) with size = dsu.(rank_a).size + dsu.(rank_b).size }
  end

let in_map map x y = x >= 0 && x < map.max_x && y >= 0 && y < map.max_y

let is_path map x y =
  in_map map x y && match map.grid.(y).(x) with Path -> true | _ -> false

let neighbors x y = [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]

let init_dsu map =
  Array.iteri
    (fun y row ->
      Array.iteri
        (fun x t ->
          match t with
          | Path ->
              List.iter
                (fun (nx, ny) ->
                  if is_path map nx ny then
                    let a = (y * map.max_x) + x in
                    let b = (ny * map.max_x) + nx in
                    dsu_union map.dsu a b)
                (neighbors x y)
          | _ -> ())
        row)
    map.grid

let mapi_flatten_filter fn list =
  List.mapi
    (fun y line ->
      Seq.mapi (fun x tile -> if fn tile then Some (x, y) else None) line
      |> List.of_seq)
    list
  |> List.flatten |> List.filter Option.is_some |> List.map Option.get

let build_map lines =
  let parsed_lines =
    List.map (fun line -> String.to_seq line |> Seq.map tile'_of_string) lines
  in
  let robots =
    mapi_flatten_filter
      (fun tile -> match tile with PathRobot -> true | _ -> false)
      parsed_lines
  in
  let shelters =
    mapi_flatten_filter
      (fun tile -> match tile with PathShelter -> true | _ -> false)
      parsed_lines
  in
  let grid =
    List.map (fun line -> Seq.map tile_of_tile' line) parsed_lines
    |> List.map Array.of_seq |> Array.of_list
  in
  let max_x, max_y = grid_size grid in
  let map =
    { grid; max_x; max_y; robots; shelters; dsu = empty_dsu max_x max_y }
  in
  init_dsu map;
  map

let build_path parents start target =
  let path = ref [] in
  let rec loop x =
    if x = start then x :: !path
    else begin
      path := x :: !path;
      loop (Hashtbl.find parents x)
    end
  in
  loop target

let path_neighbors map x y =
  List.filter (fun (x, y) -> is_path map x y) (neighbors x y)

let bfs map start target =
  let parents = Hashtbl.create 16 in
  let visited = Hashtbl.create 16 in
  let q = Queue.create () in
  Queue.add start q;
  Hashtbl.add visited start ();
  let rec loop () =
    match Queue.take_opt q with
    | None -> failwith "Can't find path"
    | Some ((x, y) as p) ->
        if p = target then build_path parents start target
        else begin
          List.iter
            (fun (nx, ny) ->
              if not (Hashtbl.mem visited (nx, ny)) then begin
                Hashtbl.add parents (nx, ny) (x, y);
                Hashtbl.add visited (nx, ny) ();
                Queue.add (nx, ny) q
              end)
            (path_neighbors map x y);
          loop ()
        end
  in
  loop ()

(** Maps consists of distint areas. Select shelter in the same area as the
    robot, using DSU *)
let shelter_for_robot map (rx, ry) =
  let a = (ry * map.max_x) + rx in
  let r_index = dsu_find map.dsu a in
  List.find
    (fun (sx, sy) ->
      let b = (sy * map.max_x) + sx in
      r_index = dsu_find map.dsu b)
    map.shelters

let find_path map robot =
  let shelter = shelter_for_robot map robot in
  bfs map robot shelter

let count_map map =
  let paths = List.map (fun robot -> find_path map robot) map.robots in
  List.fold_left (fun acc path -> acc + List.length path - 1) 0 paths

let solve_maps maps =
  List.map count_map maps |> List.fold_left (fun acc mv -> acc * mv) 1

let read_maps lines =
  List.fold_left
    (fun acc line ->
      match acc with
      | c :: rest ->
          if String.length line = 0 then [] :: c :: rest
          else (line :: c) :: rest
      | [] -> failwith "Never happens")
    [ [] ] lines
  |> List.map List.rev |> List.rev |> List.map build_map

let day10 path =
  let maps = read_maps (Common.read_lines path (fun line -> line)) in
  Printf.printf "Map value: %d\n" (solve_maps maps);
  ()

let () = Common.runner day10
