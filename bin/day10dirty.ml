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
  bfs_distances : int array array;
}

let grid_size map = (Array.length map.(0), Array.length map)

let empty_dsu max_x max_y =
  Array.init (max_y * max_x) (fun i -> { parent = i; size = 1 })

let empty_bfs_distances max_x max_y = Array.make_matrix max_y max_x (-1)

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

let build_path parents start target =
  let path = ref [] in
  let rec loop x =
    if x = start then !path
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

(* part 2 *)

let init_bfs_distances map =
  Array.iteri
    (fun y row ->
      Array.iteri
        (fun x tile ->
          match tile with
          | Path ->
              let a = (y * map.max_x) + x in
              let index = dsu_find map.dsu a in
              let shelter =
                List.find
                  (fun (sx, sy) ->
                    let b = (sy * map.max_x) + sx in
                    index = dsu_find map.dsu b)
                  map.shelters
              in
              map.bfs_distances.(y).(x) <- List.length (bfs map (x, y) shelter)
          | _ -> ())
        row)
    map.grid

let char_of_int i = Char.chr (Char.code 'A' + i)

type move = Up | Down | Left | Right | None

let calculate_move (x1, y1) (x2, y2) =
  match (x1, y1, x2, y2) with
  | x1, y1, x2, y2 when x2 = x1 + 1 && y2 = y1 -> Right
  | x1, y1, x2, y2 when x2 = x1 - 1 && y2 = y1 -> Left
  | x1, y1, x2, y2 when x2 = x1 && y2 = y1 + 1 -> Down
  | x1, y1, x2, y2 when x2 = x1 && y2 = y1 - 1 -> Up
  | x1, y1, x2, y2 when x2 = x1 && y2 = y1 -> None
  | _ -> failwith "Invalid move"

let apply_move map move (x, y) =
  let nx, ny =
    match move with
    | Up -> (x, y - 1)
    | Down -> (x, y + 1)
    | Left -> (x - 1, y)
    | Right -> (x + 1, y)
    | None -> (x, y)
  in
  if is_path map nx ny then (nx, ny) else (x, y)

let string_of_move = function
  | Up -> "U"
  | Down -> "D"
  | Left -> "L"
  | Right -> "R"
  | None -> "N"

let char_of_move = function
  | Up -> 'U'
  | Down -> 'D'
  | Left -> 'L'
  | Right -> 'R'
  | None -> 'N'

let next_moves map points targets =
  List.map2
    (fun s t ->
      let path = bfs map s t in
      if List.is_empty path then None
      else
        let point = List.hd path in
        calculate_move s point)
    points targets
  |> List.filter (fun m -> match m with None -> false | _ -> true)

let multibfs map pairs =
  let targets = List.map snd pairs in
  let visited = Hashtbl.create 32 in
  let q = Queue.create () in
  Queue.add (List.map fst pairs, []) q;
  Hashtbl.add visited (List.map fst pairs) ();
  let rec loop () =
    match Queue.take_opt q with
    | None -> failwith "Can't find paths"
    | Some (points, path) ->
        if points = targets then List.rev path
        else begin
          List.iter
            (fun move ->
              let new_points =
                List.map (fun p -> apply_move map move p) points
              in
              if not (Hashtbl.mem visited new_points) then begin
                Hashtbl.add visited new_points ();
                Queue.add (new_points, move :: path) q
              end)
            [ Up; Down; Left; Right ];
          loop ()
        end
  in
  loop ()

(* ---------- pattern database po parach robotów ---------- *)

let dirs = [| Up; Down; Left; Right |]

let d_of_move = function
  | Up -> 0
  | Down -> 1
  | Left -> 2
  | Right -> 3
  | None -> invalid_arg "None is not a move"

(* komórki jednego (rozłącznego) komponentu robota, indeksowane lokalnie *)
let enumerate_region map (sx, sy) =
  let seen = Hashtbl.create 64 in
  let cells = ref [] in
  let q = Queue.create () in
  Hashtbl.add seen (sx, sy) ();
  Queue.add (sx, sy) q;
  while not (Queue.is_empty q) do
    let x, y = Queue.pop q in
    cells := (x, y) :: !cells;
    List.iter
      (fun (nx, ny) ->
        if is_path map nx ny && not (Hashtbl.mem seen (nx, ny)) then begin
          Hashtbl.add seen (nx, ny) ();
          Queue.add (nx, ny) q
        end)
      (neighbors x y)
  done;
  let cells = Array.of_list (List.rev !cells) in
  let index = Hashtbl.create (Array.length cells) in
  Array.iteri (fun k c -> Hashtbl.add index c k) cells;
  (cells, index)

type robot_info = {
  cells : (int * int) array;
  index : (int * int, int) Hashtbl.t;
  next : int array; (* next.(k*4 + d) = lokalny indeks po ruchu d *)
  pred : int list array; (* pred.(q*4 + d) = poprzednicy q przy ruchu d *)
  target : int; (* lokalny indeks schronu *)
  to_target : int array; (* odległość każdej komórki do schronu *)
}

let robot_info map start target =
  let cells, index = enumerate_region map start in
  let n = Array.length cells in
  let next = Array.make (n * 4) 0 in
  Array.iteri
    (fun k (x, y) ->
      Array.iteri
        (fun d m ->
          let p = apply_move map m (x, y) in
          next.((k * 4) + d) <- Hashtbl.find index p)
        dirs)
    cells;
  let pred = Array.make (n * 4) [] in
  Array.iteri
    (fun k _ ->
      Array.iteri
        (fun d _ ->
          let q = next.((k * 4) + d) in
          pred.((q * 4) + d) <- k :: pred.((q * 4) + d))
        dirs)
    cells;
  let target = Hashtbl.find index target in
  let to_target = Array.make n (-1) in
  to_target.(target) <- 0;
  let q = Queue.create () in
  Queue.add target q;
  while not (Queue.is_empty q) do
    let a = Queue.pop q in
    let d = to_target.(a) in
    for m = 0 to 3 do
      List.iter
        (fun a' ->
          if to_target.(a') = -1 then begin
            to_target.(a') <- d + 1;
            Queue.add a' q
          end)
        pred.((a * 4) + m)
    done
  done;
  { cells; index; next; pred; target; to_target }

(* opt_ij: najkrótsze wspólne słowo dla pary robotów, BFS w tył na produkcie *)
let pair_opt ri rj =
  let ni = Array.length ri.cells in
  let nj = Array.length rj.cells in
  let dist = Array.make (ni * nj) (-1) in
  let q = Queue.create () in
  let goal = (ri.target * nj) + rj.target in
  dist.(goal) <- 0;
  Queue.add goal q;
  while not (Queue.is_empty q) do
    let k = Queue.pop q in
    let a = k / nj and b = k mod nj in
    let d = dist.(k) in
    for m = 0 to 3 do
      List.iter
        (fun a' ->
          List.iter
            (fun b' ->
              let k' = (a' * nj) + b' in
              if dist.(k') = -1 then begin
                dist.(k') <- d + 1;
                Queue.add k' q
              end)
            rj.pred.((b * 4) + m))
        ri.pred.((a * 4) + m)
    done
  done;
  (ni, nj, dist)

let build_pair_tables infos =
  let n = Array.length infos in
  let acc = ref [] in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let ni, nj, dist = pair_opt infos.(i) infos.(j) in
      acc := (i, j, ni, nj, dist) :: !acc
    done
  done;
  Array.of_list (List.rev !acc)

let start_state infos starts =
  Array.mapi (fun i p -> Hashtbl.find infos.(i).index p) (Array.of_list starts)

let step infos state move =
  let d = d_of_move move in
  Array.mapi (fun i k -> infos.(i).next.((k * 4) + d)) state

let is_goal infos state =
  let ok = ref true in
  Array.iteri (fun i k -> if k <> infos.(i).target then ok := false) state;
  !ok

(* h = max po parach opt_ij; max_int oznacza stan bez wspólnej kontynuacji *)
let h_state infos tables state =
  let dead = ref false in
  let h = ref 0 in
  if Array.length tables = 0 then
    Array.iteri
      (fun i k ->
        let d = infos.(i).to_target.(k) in
        if d < 0 then dead := true else h := max !h d)
      state
  else
    Array.iter
      (fun (i, j, _ni, nj, dist) ->
        let d = dist.((state.(i) * nj) + state.(j)) in
        if d < 0 then dead := true else h := max !h d)
      tables;
  if !dead then max_int else !h

module StateSet = Set.Make (struct
  type t = int array

  let compare = compare
end)

type ida_result = Found of move list | Exceeded of int

let ida_star map pairs =
  let infos =
    Array.of_list (List.map (fun (s, t) -> robot_info map s t) pairs)
  in
  let tables = build_pair_tables infos in
  let start = start_state infos (List.map fst pairs) in

  let rec search state moves visited g bound =
    let h = h_state infos tables state in
    if h = max_int then Exceeded max_int
    else
      let f = g + h in
      if f > bound then Exceeded f
      else if is_goal infos state then Found (List.rev moves)
      else begin
        let children =
          [ Up; Down; Left; Right ]
          |> List.filter_map (fun m ->
              let np = step infos state m in
              if StateSet.mem np visited then None
              else Some (m, np, h_state infos tables np))
          |> List.sort (fun (_, _, h1) (_, _, h2) -> compare h1 h2)
        in
        let rec try_children = function
          | [] -> Exceeded max_int
          | (m, np, _) :: rest -> (
              match
                search np (m :: moves) (StateSet.add np visited) (g + 1) bound
              with
              | Found _ as r -> r
              | Exceeded fm -> (
                  match try_children rest with
                  | Exceeded rm -> Exceeded (min fm rm)
                  | Found _ as r -> r))
        in
        try_children children
      end
  in

  let rec loop bound =
    match search start [] (StateSet.singleton start) 0 bound with
    | Found path -> path
    | Exceeded new_bound ->
        if new_bound = max_int then failwith "Can't find paths"
        else loop (max (bound + 1) new_bound)
  in
  loop (h_state infos tables start)

(* let ida_star map pairs = *)
(*   let targets = List.map snd pairs in *)
(*   let starts = List.map fst pairs in *)
(*   let bound = ref (h map starts) in *)
(*   let path = ref [ starts ] in *)
(**)
(*   let rec search path g bound = *)
(*     if targets = List.hd !path then Option.None *)
(*     else *)
(*       let points = List.hd !path in *)
(*       let f = g + h map points in *)
(*       if f > bound then Some f *)
(*       else *)
(*         let min = ref max_int in *)
(*         let rec try_moves moves = *)
(*           match moves with *)
(*           | [] -> Some !min *)
(*           | m :: rest -> *)
(*               let new_points = List.map (apply_move map m) points in *)
(*               if List.mem new_points !path then try_moves rest *)
(*               else begin *)
(*                 path := new_points :: !path; *)
(*                 match search path (g + 1) bound with *)
(*                 | None -> None *)
(*                 | Some new_min -> begin *)
(*                     if new_min < !min then min := new_min; *)
(*                     path := List.tl !path; *)
(*                     try_moves rest *)
(*                   end *)
(*               end *)
(*         in *)
(*         try_moves [ Up; Down; Left; Right ] *)
(*   in *)
(**)
(*   let rec loop () = *)
(*     let t = search path 0 !bound in *)
(*     match t with *)
(*     | None -> List.rev !path *)
(*     | Some new_bound -> *)
(*         bound := new_bound; *)
(*         loop () *)
(*   in *)
(*   loop () *)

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
  List.fold_left (fun acc path -> acc + List.length path) 0 paths

let solve_maps maps =
  List.map count_map maps |> List.fold_left (fun acc mv -> acc * mv) 1

let find_multipath map =
  let pairs = List.map2 (fun r s -> (r, s)) map.robots map.shelters in
  multibfs map pairs

let find_ida map =
  (* let pairs = List.map (fun r -> (r, shelter_for_robot map r)) map.robots in *)
  let pairs = List.map2 (fun r s -> (r, s)) map.robots map.shelters in
  ida_star map pairs

let solve_multimaps maps =
  List.map find_multipath maps
  |> List.fold_left
       (fun acc mv ->
         Printf.printf "Path length: %d %s\n" (List.length mv)
           (List.map char_of_move mv |> List.to_seq |> String.of_seq);
         acc * List.length mv)
       1

let solve_multimaps_ida maps =
  List.map find_ida maps
  |> List.fold_left
       (fun acc mv ->
         Printf.printf "Path length (ida*): %d %s\n" (List.length mv)
           (List.map char_of_move mv |> List.to_seq |> String.of_seq);
         acc * List.length mv)
       1

(***********)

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
    {
      grid;
      max_x;
      max_y;
      robots;
      shelters;
      dsu = empty_dsu max_x max_y;
      bfs_distances = empty_bfs_distances max_x max_y;
    }
  in
  init_dsu map;
  init_bfs_distances map;
  map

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

  (* part 2 *)
  (* Printf.printf "Multimap value: %d\n" (solve_multimaps maps); *)
  Printf.printf "Multimap value: %d\n" (solve_multimaps_ida maps);
  ()

let () = Common.runner day10
