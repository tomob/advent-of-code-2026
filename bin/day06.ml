open Aoc_2026
module IntSet = Set.Make (Int)

let parse_line line =
  match String.split_on_char '-' line with
  | [] -> raise (Invalid_argument ("Incorrect input line: " ^ line))
  | from :: to_ ->
      let tos = String.split_on_char ',' (List.hd to_) in
      (int_of_string from, List.map int_of_string tos)

let build_connections manual_lines =
  let connections = Hashtbl.create 16 in
  List.iter
    (fun (from, tos) ->
      begin match Hashtbl.find_opt connections from with
      | None -> Hashtbl.add connections from (IntSet.of_list tos)
      | Some set ->
          Hashtbl.replace connections from
            (IntSet.union set (IntSet.of_list tos))
      end;
      List.iter
        (fun i ->
          match Hashtbl.find_opt connections i with
          | None -> Hashtbl.add connections i (IntSet.singleton from)
          | Some set ->
              Hashtbl.replace connections i
                (IntSet.union set (IntSet.singleton from)))
        tos)
    manual_lines;
  connections

let partition connections =
  let edges, insides =
    Seq.partition (fun (k, v) -> IntSet.cardinal v < 4) connections
  in
  (IntSet.of_seq (Seq.map fst edges), insides)

let find_middle connections =
  let rec loop edges insides =
    if Seq.length insides == 1 then
      Seq.uncons insides |> Option.get |> fst |> fst
    else
      let insides_without_edges =
        Seq.map
          (fun (from, tos) ->
            (from, IntSet.filter (fun t -> not (IntSet.mem t edges)) tos))
          insides
      in
      let new_edges, new_insides = partition insides_without_edges in
      loop new_edges new_insides
  in
  let edges, insides = partition (Hashtbl.to_seq connections) in
  loop edges insides

let day06 path =
  let manual = Common.read_lines path parse_line in
  let connections = build_connections manual in
  let middle = find_middle connections in
  Printf.printf "Middle item: %d\n" middle

let () = Common.runner day06
