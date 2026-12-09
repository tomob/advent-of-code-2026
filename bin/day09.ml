open Aoc_2026

type direction =
  | TopDown
  | LeftRight
  | DownLeft
  | DownRight
  | TopLeft
  | TopRight

let char_of_direction = function
  | TopDown -> '|'
  | LeftRight -> '-'
  | DownLeft -> '7'
  | DownRight -> 'F'
  | TopLeft -> 'J'
  | TopRight -> 'L'

let direction_of_char = function
  | '|' -> TopDown
  | '-' -> LeftRight
  | '7' -> DownLeft
  | 'F' -> DownRight
  | 'J' -> TopLeft
  | 'L' -> TopRight
  | c -> failwith (Printf.sprintf "Invalid tile character: %c" c)

let all_directions =
  [ TopDown; LeftRight; DownLeft; DownRight; TopLeft; TopRight ]

let all_direction_chars = List.map char_of_direction all_directions

type tile = Obstruction | Trace of direction | Damaged of direction list
type dsu_item = { parent : int; size : int }

type board = {
  grid : tile array array;
  max_x : int;
  max_y : int;
  total : int;
  dsu : dsu_item array;
      (* DSU = Disjoine Set Union. Used for quickly detecting cycles *)
}

let empty_dsu max_x max_y =
  Array.init (max_y * max_x) (fun i -> { parent = i; size = 1 })

let char_of_tile = function
  | Obstruction -> '#'
  | Trace direction -> char_of_direction direction
  | Damaged _ -> '.'

let tile_of_char = function
  | '#' -> Obstruction
  | '.' -> Damaged all_directions
  | c -> Trace (direction_of_char c)

let score_direction = function
  | TopDown -> 2
  | LeftRight -> 3
  | DownLeft -> 7
  | DownRight -> 5
  | TopLeft -> 13
  | TopRight -> 11

let score_tile = function
  | Obstruction | Damaged _ -> 0
  | Trace direction -> score_direction direction

let score_board board =
  let sum = ref 0 in
  Array.iteri
    (fun y row ->
      Array.iteri
        (fun x tile ->
          let factor = 1 + (x * 1000) + y in
          sum := !sum + (factor * score_tile tile))
        row)
    board.grid;
  !sum

let grid_size board = (Array.length board.(0), Array.length board)
let copy_grid = Array.map Array.copy

type side = Up | Down | Left | Right

let string_of_side = function
  | Up -> "Up"
  | Down -> "Down"
  | Left -> "Left"
  | Right -> "Right"

let all_sides = [ Up; Down; Left; Right ]

let opposite = function
  | Up -> Down
  | Down -> Up
  | Left -> Right
  | Right -> Left

let open_sides_of_direction = function
  | TopDown -> [ Up; Down ]
  | LeftRight -> [ Left; Right ]
  | DownLeft -> [ Down; Left ]
  | DownRight -> [ Down; Right ]
  | TopLeft -> [ Up; Left ]
  | TopRight -> [ Up; Right ]

let closed_sides_of_direction = function
  | TopDown -> [ Left; Right ]
  | LeftRight -> [ Up; Down ]
  | DownLeft -> [ Up; Right ]
  | DownRight -> [ Up; Left ]
  | TopLeft -> [ Down; Right ]
  | TopRight -> [ Down; Left ]

let neighbor board x y = function
  | Up -> if y = 0 then None else Some board.grid.(y - 1).(x)
  | Down -> if y = board.max_y - 1 then None else Some board.grid.(y + 1).(x)
  | Left -> if x = 0 then None else Some board.grid.(y).(x - 1)
  | Right -> if x = board.max_x - 1 then None else Some board.grid.(y).(x + 1)

let step x y = function
  | Up -> (x, y - 1)
  | Down -> (x, y + 1)
  | Left -> (x - 1, y)
  | Right -> (x + 1, y)

let blocked_side board x y side =
  match neighbor board x y side with
  | Some (Trace d) -> List.mem (opposite side) (open_sides_of_direction d)
  | _ -> false

let can_connect_side board x y side =
  match neighbor board x y side with
  | Some (Damaged _) -> true
  | Some (Trace d) -> List.mem (opposite side) (open_sides_of_direction d)
  | _ -> false

let can_connect board x y direction =
  List.for_all (can_connect_side board x y) (open_sides_of_direction direction)

let blocks board x y direction =
  List.exists (blocked_side board x y) (closed_sides_of_direction direction)

let is_possible board x y direction =
  if can_connect board x y direction && not (blocks board x y direction) then
    Some direction
  else None

let reduce_tile board x y =
  let tile = board.grid.(y).(x) in
  match tile with
  | Obstruction | Trace _ -> tile
  | Damaged possible -> (
      let new_possible = List.filter_map (is_possible board x y) possible in
      match new_possible with
      | [] -> failwith "Inconsistent map"
      | [ x ] -> Trace x
      | _ -> Damaged new_possible)

let reduce_once board =
  let new_grid = copy_grid board.grid in
  let changes_made = ref false in
  for y = 0 to board.max_y - 1 do
    for x = 0 to board.max_x - 1 do
      let new_tile = reduce_tile board x y in
      if new_tile <> board.grid.(y).(x) then begin
        changes_made := true;
        new_grid.(y).(x) <- new_tile
      end
    done
  done;
  if !changes_made then Some { board with grid = new_grid } else None

let rec reduce board =
  match reduce_once board with None -> board | Some b -> reduce b

let find_first_tile board fn =
  Array.find_mapi
    (fun y row ->
      Array.find_mapi
        (fun x tile ->
          Option.bind (fn tile) (fun possible -> Some ((x, y), possible)))
        row)
    board.grid

let find_first_damaged board =
  find_first_tile board (function
    | Obstruction | Trace _ -> None
    | Damaged possible -> Some possible)

let find_first_trace board =
  find_first_tile board (function Trace dir -> Some dir | _ -> None)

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

let in_board board x y = x >= 0 && x < board.max_x && y >= 0 && y < board.max_y

let linked board x y side =
  let nx, ny = step x y side in
  in_board board nx ny
  &&
  match board.grid.(ny).(nx) with
  | Trace d -> List.mem (opposite side) (open_sides_of_direction d)
  | _ -> false

let init_dsu board =
  Array.iteri
    (fun y row ->
      Array.iteri
        (fun x t ->
          match t with
          | Trace d ->
              List.iter
                (fun side ->
                  if linked board x y side then
                    let nx, ny = step x y side in
                    let a = (y * board.max_x) + x in
                    let b = (ny * board.max_x) + nx in
                    dsu_union board.dsu a b)
                (open_sides_of_direction d)
          | _ -> ())
        row)
    board.grid

exception Contradiction
exception Solved of board

let commit_trace board x y d =
  let i = (y * board.max_x) + x in
  board.dsu.(i) <- { parent = i; size = 1 };
  board.grid.(y).(x) <- Trace d;
  let neighbors =
    List.filter_map
      (fun side ->
        if linked board x y side then
          let nx, ny = step x y side in
          Some ((ny * board.max_x) + nx)
        else None)
      (open_sides_of_direction d)
  in
  match neighbors with
  | [ a; b ] when dsu_find board.dsu a = dsu_find board.dsu b ->
      let l = board.dsu.(dsu_find board.dsu a).size + 1 in
      if l = board.total then raise (Solved board) else raise Contradiction
  | ns -> List.iter (fun n -> dsu_union board.dsu i n) ns
(*  ^^ either one or zero elements, this pattern simplifies matching *)

let neighbors x y = [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]

let propagate board x y =
  let q = Queue.create () in
  let in_queue = Hashtbl.create 64 in
  let enqueue x y =
    if in_board board x y && not (Hashtbl.mem in_queue (x, y)) then begin
      Hashtbl.add in_queue (x, y) ();
      Queue.add (x, y) q
    end
  in
  List.iter (fun (x, y) -> enqueue x y) (neighbors x y);
  let rec loop () =
    match Queue.take_opt q with
    | None -> ()
    | Some (x, y) ->
        Hashtbl.remove in_queue (x, y);
        (match board.grid.(y).(x) with
        | Damaged _ ->
            let t = reduce_tile board x y in
            if t <> board.grid.(y).(x) then begin
              (match t with
              | Trace d -> commit_trace board x y d
              | _ -> board.grid.(y).(x) <- t);
              List.iter (fun (x, y) -> enqueue x y) (neighbors x y)
            end
        | _ -> ());
        loop ()
  in
  loop ()

let solve board =
  init_dsu board;
  let rec search board =
    match find_first_damaged board with
    | None -> Some board
    | Some ((x, y), possible) ->
        let rec try_dirs = function
          | [] -> None
          | d :: rest -> (
              try
                let new_grid = copy_grid board.grid in
                let nb =
                  { board with grid = new_grid; dsu = Array.copy board.dsu }
                in
                commit_trace nb x y d;
                propagate nb x y;
                match search nb with Some _ as r -> r | None -> try_dirs rest
              with Contradiction | Failure _ -> try_dirs rest)
        in
        try_dirs possible
  in
  try match search board with Some b -> b | None -> failwith "No solution"
  with Solved b -> b

let count_total grid =
  let sum_row =
    Array.fold_left (fun s -> function Obstruction -> s + 1 | _ -> s) 0
  in
  let sum_obstructions = Array.fold_left (fun sum row -> sum + sum_row row) 0 in
  let max_x, max_y = grid_size grid in
  (max_x * max_y) - sum_obstructions grid

let day09 path =
  let grid = Common.read_grid path tile_of_char in
  let max_x, max_y = grid_size grid in
  let total = count_total grid in
  let board = { grid; max_x; max_y; total; dsu = empty_dsu max_x max_y } in
  let reduced = reduce board in
  Printf.printf "Board score: %d\n" (score_board reduced);

  (* part 2 *)
  let solved = solve reduced in
  Printf.printf "Solved board score: %d\n" (score_board solved);
  ()

let () = Common.runner day09
