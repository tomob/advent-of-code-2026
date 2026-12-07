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

let day07 path =
  let instructions =
    Common.read_lines path parse_instruction |> List.to_seq |> Hashtbl.of_seq
  in
  let x, y = resolve "SHOVEL" instructions in
  Printf.printf "SHOVEL is at %d,%d\n" x y

let () = Common.runner day07
