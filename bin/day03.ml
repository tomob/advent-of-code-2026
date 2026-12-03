open Aoc_2026

let is_square map start_x start_y size =
  map.(start_x).(start_y) = '#'
  && map.(start_x + size).(start_y) = '#'
  && map.(start_x).(start_y + size) = '#'
  && map.(start_x + size).(start_y + size) = '#'

let count_squares map =
  let max_y = Array.length map in
  let max_x = Array.length map.(0) in
  let squares = ref 0 in
  Array.iteri
    (fun j row ->
      Array.iteri
        (fun i _ ->
          for s = 1 to min (max_x - i) (max_y - j) - 1 do
            if is_square map i j s then incr squares
          done)
        row)
    map;
  !squares

let day03 data_file =
  let map = Common.read_char_grid data_file in
  (* Common.print_char_grid map; *)
  Printf.printf "Squares: %d\n" (count_squares map)

let () = Common.runner day03
