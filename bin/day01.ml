open Aoc_2026

let () =
  if Array.length Sys.argv < 2 then
    raise (Invalid_argument "Usage: day01 <input file>")
  else
  let input = Common.read_lines Sys.argv.(1) int_of_string in
  print_endline (List.hd input |> string_of_int)
