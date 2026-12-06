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

(* part 2 *)

let degree connections v = IntSet.cardinal (Hashtbl.find connections v)

let square_side connections =
  Hashtbl.length connections |> float_of_int |> sqrt |> int_of_float |> fun s ->
  s - 1

let corners connections =
  Hashtbl.fold
    (fun v _ acc -> if degree connections v = 2 then v :: acc else acc)
    connections []

let bfs_distances connections source =
  let dist = Hashtbl.create 64 in
  let queue = Queue.create () in
  Hashtbl.add dist source 0;
  Queue.add source queue;
  while not (Queue.is_empty queue) do
    let v = Queue.pop queue in
    let d = Hashtbl.find dist v in
    IntSet.iter
      (fun w ->
        if not (Hashtbl.mem dist w) then begin
          Hashtbl.add dist w (d + 1);
          Queue.add w queue
        end)
      (Hashtbl.find connections v)
  done;
  dist

(* one distance map per corner, computed once *)
let corner_distances connections cs =
  let tbl = Hashtbl.create 4 in
  List.iter (fun c -> Hashtbl.add tbl c (bfs_distances connections c)) cs;
  tbl

(* opposite corner = the corner farthest from [a] *)
let opposite_corner cs dists a =
  let da = Hashtbl.find dists a in
  let corners = List.filter (fun c -> c <> a) cs in
  List.fold_left
    (fun best c -> if Hashtbl.find da c > Hashtbl.find da best then c else best)
    (List.hd corners) (List.tl corners)

(* the two corners sharing an edge with [a] *)
let axis_corners cs a opposite =
  let corners = List.filter (fun c -> c <> a && c <> opposite) cs in
  (List.nth corners 0, List.nth corners 1)

(* x = (d_a - d_b + L) / 2,  y = d_a - x *)
let coords_from_corners dists a x_corner len =
  let da = Hashtbl.find dists a in
  let dx = Hashtbl.find dists x_corner in
  let coords = Hashtbl.create (Hashtbl.length da) in
  Hashtbl.iter
    (fun v d ->
      let x = (d - Hashtbl.find dx v + len) / 2 in
      let y = d - x in
      Hashtbl.add coords v (x, y))
    da;
  coords

let translation coords v target =
  let x, y = Hashtbl.find coords v in
  let tx, ty = target in
  (tx - x, ty - y)

let translate coords (tx, ty) =
  let out = Hashtbl.create (Hashtbl.length coords) in
  Hashtbl.iter (fun v (x, y) -> Hashtbl.add out v (x + tx, y + ty)) coords;
  out

let coords_match coords known =
  List.for_all
    (fun (v, p) ->
      let q = Hashtbl.find coords v in
      q = p)
    known

(* one of the 8 grids: corner [a] + chosen x-axis corner *)
let attempt known dists len a x_corner =
  let coords = coords_from_corners dists a x_corner len in
  match known with
  | [] -> Some coords
  | (v0, p0) :: rest ->
      let shifted = translate coords (translation coords v0 p0) in
      if coords_match shifted rest then Some shifted else None

let rec try_axes known dists len a (xc1, xc2) =
  match attempt known dists len a xc1 with
  | Some _ as ok -> ok
  | None -> attempt known dists len a xc2

let assign_coords connections known =
  let len = square_side connections in
  let cs = corners connections in
  let dists = corner_distances connections cs in
  let rec try_corners = function
    | [] -> None
    | a :: rest -> (
        let opp = opposite_corner cs dists a in
        match try_axes known dists len a (axis_corners cs a opp) with
        | Some _ as ok -> ok
        | None -> try_corners rest)
  in
  try_corners cs

let test_known = [ (1, (11, 20)); (2, (10, 22)); (3, (12, 20)) ]
let known = [ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)) ]

let day06 path =
  let manual = Common.read_lines path parse_line in
  let connections = build_connections manual in
  let middle = find_middle connections in
  Printf.printf "Middle item: %d\n" middle;

  (* part 2 *)
  let grid = assign_coords connections known |> Option.get in
  let coords_2026 = Hashtbl.find grid 2026 in
  Printf.printf "Light 2026 has coordinates %d,%d\n" (fst coords_2026)
    (snd coords_2026)

let () = Common.runner day06
