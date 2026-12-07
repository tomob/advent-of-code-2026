open Aoc_2026

type instruction =
  | At of int * int
  | From of string * int * int
  | Between of string * string

let string_of_instruction = function
  | name, At (x, y) -> Printf.sprintf "%s @ (%d,%d)" name x y
  | name, From (other, dx, dy) ->
      Printf.sprintf "%s is (%d,%d) from %s" name dx dy other
  | name, Between (o1, o2) ->
      Printf.sprintf "%s is between %s and %s" name o1 o2

let at_parser = Str.regexp {|\(.+\) is at \([-0-9]+\),\([-0-9]+\)|}
let from_parser = Str.regexp {|\(.+\) is \([-+0-9]+\),\([-+0-9]+\) from \(.+\)|}
let between_parser = Str.regexp {|\(.+\) is between \(.+\) and \(.+\)|}

let parse_instruction line =
  if Str.string_match at_parser line 0 then
    ( Str.matched_group 1 line,
      At
        ( Str.matched_group 2 line |> int_of_string,
          Str.matched_group 3 line |> int_of_string ) )
  else if Str.string_match from_parser line 0 then
    ( Str.matched_group 1 line,
      From
        ( Str.matched_group 4 line,
          Str.matched_group 2 line |> int_of_string,
          Str.matched_group 3 line |> int_of_string ) )
  else if Str.string_match between_parser line 0 then
    ( Str.matched_group 1 line,
      Between (Str.matched_group 2 line, Str.matched_group 3 line) )
  else raise (Invalid_argument ("WTF? " ^ line))

let rec resolve name instructions =
  match Hashtbl.find instructions name with
  | At (x, y) -> (x, y)
  | From (other, dx, dy) ->
      let x, y = resolve other instructions in
      (x + dx, y + dy)
  | Between (o1, o2) ->
      let x1, y1 = resolve o1 instructions in
      let x2, y2 = resolve o2 instructions in
      ((x1 + x2) / 2, (y1 + y2) / 2)

(* Gauss *)

module StringSet = Set.Make (String)

let all_variables instructions =
  let names = ref StringSet.empty in
  List.iter
    (function
      | name, At _ -> names := StringSet.add name !names
      | name, From (o, _, _) ->
          names := StringSet.add name !names |> StringSet.add o
      | name, Between (o1, o2) ->
          names :=
            StringSet.add name !names |> StringSet.add o1 |> StringSet.add o2)
    instructions;
  StringSet.to_seq !names
  |> Seq.mapi (fun i name -> (name, i))
  |> Hashtbl.of_seq

let build_matrix instructions variables =
  let matrix =
    Array.make_matrix (List.length instructions) (Hashtbl.length variables) 0.0
  in
  let vals = Array.make_matrix (List.length instructions) 2 0.0 in
  let index name = Hashtbl.find variables name in
  List.iteri
    (fun i -> function
      | name, At (x, y) ->
          matrix.(i).(index name) <- 1.0;
          vals.(i).(0) <- float_of_int x;
          vals.(i).(1) <- float_of_int y
      | name, From (other, x, y) ->
          matrix.(i).(index name) <- 1.0;
          matrix.(i).(index other) <- -1.0;
          vals.(i).(0) <- float_of_int x;
          vals.(i).(1) <- float_of_int y
      | name, Between (o1, o2) ->
          matrix.(i).(index name) <- 2.0;
          matrix.(i).(index o1) <- -1.0;
          matrix.(i).(index o2) <- -1.0)
    instructions;
  (matrix, vals)

let pick_pivot matrix row max col =
  Seq.fold_left
    (fun best i ->
      if abs_float matrix.(i).(col) > abs_float matrix.(best).(col) then i
      else best)
    row
    (Seq.take (max - row) (Seq.ints row))

let swap_rows matrix i j =
  let tmp = matrix.(i) in
  matrix.(i) <- matrix.(j);
  matrix.(j) <- tmp

(* https://en.wikipedia.org/wiki/Gaussian_elimination *)
let pivot_and_eliminate matrix vals =
  let m = Array.length matrix in
  let n = Array.length matrix.(0) in
  let r = ref 0 in
  let pivot_cols = ref [] in
  Seq.iter
    (fun col ->
      if !r <> m then begin
        let p = pick_pivot matrix !r m col in
        if matrix.(p).(col) <> 0.0 then begin
          swap_rows matrix !r p;
          swap_rows vals !r p;
          for i = !r + 1 to m - 1 do
            let f = matrix.(i).(col) /. matrix.(!r).(col) in
            if f <> 0.0 then begin
              for j = col to n - 1 do
                matrix.(i).(j) <- matrix.(i).(j) -. (f *. matrix.(!r).(j))
              done;
              vals.(i).(0) <- vals.(i).(0) -. (f *. vals.(!r).(0));
              vals.(i).(1) <- vals.(i).(1) -. (f *. vals.(!r).(1))
            end
          done;
          pivot_cols := col :: !pivot_cols;
          incr r
        end
      end)
    (Seq.take n (Seq.ints 0));
  List.rev !pivot_cols

let calculate_values matrix vals pivot_cols =
  let n = Array.length matrix.(0) in
  let x = Array.make_matrix n 2 0.0 in
  for k = List.length pivot_cols - 1 downto 0 do
    let col = List.nth pivot_cols k in
    let s1 = ref vals.(k).(0) in
    let s2 = ref vals.(k).(1) in
    for j = col + 1 to n - 1 do
      s1 := !s1 -. (matrix.(k).(j) *. x.(j).(0));
      s2 := !s2 -. (matrix.(k).(j) *. x.(j).(1))
    done;
    x.(col).(0) <- !s1 /. matrix.(k).(col);
    x.(col).(1) <- !s2 /. matrix.(k).(col)
  done;
  (* Convert to int array array *)
  Array.map (fun row -> Array.map int_of_float row) x

let gauss matrix vals =
  let pivot_cols = pivot_and_eliminate matrix vals in
  calculate_values matrix vals pivot_cols

let day07 path =
  let instructions =
    Common.read_lines path parse_instruction |> List.to_seq |> Hashtbl.of_seq
  in
  let x, y = resolve "SHOVEL" instructions in
  Printf.printf "SHOVEL is at %d,%d\n" x y;

  (* part 2 *)
  let instructions = Common.read_lines path parse_instruction in
  let variables = all_variables (Common.read_lines path parse_instruction) in
  let matrix, val_matrix = build_matrix instructions variables in
  let solved = gauss matrix val_matrix in
  let x = solved.(Hashtbl.find variables "X").(0) in
  let y = solved.(Hashtbl.find variables "X").(1) in
  Printf.printf "X is at %d,%d\n" x y

let () = Common.runner day07
