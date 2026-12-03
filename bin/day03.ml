open Aoc_2026

let is_square map points = List.for_all (fun (x, y) -> map.(y).(x) = '#') points

let simple_squares max start_x start_y s =
  if start_x + s >= max || start_y + s >= max then []
  else
    [
      [
        (start_x, start_y);
        (start_x + s, start_y);
        (start_x + s, start_y + s);
        (start_x, start_y + s);
      ];
    ]

let pairs_with_sum n = List.init n (fun i -> (n - i, i))

let rotated_squares max start_x start_y s =
  (* dx + dy below is equal s, so testing s here *)
  if start_y + s >= max then []
  else
    List.filter_map
      (fun (dx, dy) ->
        if start_x + dx < max && start_x - dy >= 0 then
          Some
            [
              (start_x, start_y);
              (start_x + dx, start_y + dy);
              (start_x + dx - dy, start_y + dx + dy);
              (start_x - dy, start_y + dx);
            ]
        else None)
      (pairs_with_sum s)

let count_squares map square_gen =
  let max = Array.length map in
  (* Map is also a square. Max on one axis is equal to max on the other axis *)
  let squares = ref 0 in
  Array.iteri
    (fun j row ->
      Array.iteri
        (fun i c ->
          if c = '#' then
            for s = 1 to max - 1 do
              List.iter
                (fun square -> if is_square map square then incr squares)
                (square_gen max i j s)
            done)
        row)
    map;
  !squares

let day03 data_file =
  let map = Common.read_char_grid data_file in
  Printf.printf "Squares: %d\n" (count_squares map simple_squares);
  Printf.printf "Squares: %d\n" (count_squares map rotated_squares)

let () = Common.runner day03
