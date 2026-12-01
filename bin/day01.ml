open Aoc_2026

let count_ids list_of_ids =
  let counts = Hashtbl.create 10 in
  List.iter
    (fun id ->
      let count_id =
        Hashtbl.find_opt counts id
        |> Option.value ~default:0
      in
      Hashtbl.replace counts id (count_id + 1))
    list_of_ids;
  Hashtbl.fold (fun c n l -> (c,n) :: l) counts []
  |> List.sort (fun (_,n1)(_,n2) -> n2 - n1)

let () =
  if Array.length Sys.argv < 2 then
    raise (Invalid_argument "Usage: day01 <input file>")
  else
  let input = Common.read_lines Sys.argv.(1) int_of_string in
  let counts = count_ids input in
  let counts = List.map fst counts in
  let answer1 = List.nth counts 0 * List.nth counts 1 * List.nth counts 2 in
  let n = List.length counts - 1 in
  let answer2 = List.nth counts n * List.nth counts (n-1) * List.nth counts (n-2) in
  print_endline ("Max Ids multiplied: " ^ (answer1 |> string_of_int));
  print_endline ("Min Ids multiplied: " ^ (answer2 |> string_of_int))
