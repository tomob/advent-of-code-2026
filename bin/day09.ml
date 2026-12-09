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
type board = { board : tile array array; max_x : int; max_y : int }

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
    board.board;
  !sum

let board_size board = (Array.length board.(0), Array.length board)
let copy_board = Array.map Array.copy

type side = Up | Down | Left | Right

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
  | Up -> if y = 0 then None else Some board.board.(y - 1).(x)
  | Down -> if y = board.max_y - 1 then None else Some board.board.(y + 1).(x)
  | Left -> if x = 0 then None else Some board.board.(y).(x - 1)
  | Right -> if x = board.max_x - 1 then None else Some board.board.(y).(x + 1)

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
  let tile = board.board.(y).(x) in
  match tile with
  | Obstruction | Trace _ -> tile
  | Damaged possible -> (
      let new_possible = List.filter_map (is_possible board x y) possible in
      match new_possible with
      | [] -> failwith "Inconsistent map"
      | [ x ] -> Trace x
      | _ -> Damaged new_possible)

let reduce_once board =
  let new_board = copy_board board.board in
  let changes_made = ref false in
  for x = 0 to board.max_x - 1 do
    for y = 0 to board.max_y - 1 do
      let new_tile = reduce_tile board x y in
      if new_tile <> board.board.(y).(x) then begin
        changes_made := true;
        new_board.(y).(x) <- new_tile
      end
    done
  done;
  if !changes_made then Some { board with board = new_board } else None

let rec reduce board =
  match reduce_once board with None -> board | Some b -> reduce b

let day09 path =
  let board = Common.read_grid path tile_of_char in
  let max_x, max_y = board_size board in
  let board = { board; max_x; max_y } in
  let reduced = reduce board in
  Printf.printf "Board score: %d\n" (score_board reduced)

let () = Common.runner day09
