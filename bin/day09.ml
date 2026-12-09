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

let can_connect_up board x y =
  if y = 0 then false
  else
    match board.board.(y - 1).(x) with
    | Damaged _ | Trace TopDown | Trace DownLeft | Trace DownRight -> true
    | _ -> false

let can_connect_down board x y =
  if y = board.max_y - 1 then false
  else
    match board.board.(y + 1).(x) with
    | Damaged _ | Trace TopDown | Trace TopLeft | Trace TopRight -> true
    | _ -> false

let can_connect_right board x y =
  if x = board.max_x - 1 then false
  else
    match board.board.(y).(x + 1) with
    | Damaged _ | Trace LeftRight | Trace TopLeft | Trace DownLeft -> true
    | _ -> false

let can_connect_left board x y =
  if x = 0 then false
  else
    match board.board.(y).(x - 1) with
    | Damaged _ | Trace LeftRight | Trace TopRight | Trace DownRight -> true
    | _ -> false

let blocks_up board x y =
  if y = 0 then false
  else
    match board.board.(y - 1).(x) with
    | Trace TopDown | Trace DownLeft | Trace DownRight -> true
    | _ -> false

let blocks_down board x y =
  if y = board.max_y - 1 then false
  else
    match board.board.(y + 1).(x) with
    | Trace TopDown | Trace TopLeft | Trace TopRight -> true
    | _ -> false

let blocks_right board x y =
  if x = board.max_x - 1 then false
  else
    match board.board.(y).(x + 1) with
    | Trace LeftRight | Trace TopLeft | Trace DownLeft -> true
    | _ -> false

let blocks_left board x y =
  if x = 0 then false
  else
    match board.board.(y).(x - 1) with
    | Trace LeftRight | Trace TopRight | Trace DownRight -> true
    | _ -> false

let blocks board x y direction =
  match direction with
  | TopDown -> blocks_left board x y || blocks_right board x y
  | LeftRight -> blocks_up board x y || blocks_down board x y
  | DownLeft -> blocks_up board x y || blocks_right board x y
  | DownRight -> blocks_up board x y || blocks_left board x y
  | TopLeft -> blocks_down board x y || blocks_right board x y
  | TopRight -> blocks_down board x y || blocks_left board x y

let connects board x y direction =
  match direction with
  | TopDown -> can_connect_up board x y && can_connect_down board x y
  | LeftRight -> can_connect_left board x y && can_connect_right board x y
  | DownLeft -> can_connect_down board x y && can_connect_left board x y
  | DownRight -> can_connect_down board x y && can_connect_right board x y
  | TopLeft -> can_connect_up board x y && can_connect_left board x y
  | TopRight -> can_connect_up board x y && can_connect_right board x y

let is_possible board x y direction =
  if connects board x y direction && not (blocks board x y direction) then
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
