open Aoc_2026

let waypoint_section = String.to_seq "roygbv"
let waypoints = Seq.cycle waypoint_section |> Seq.drop 1
(* Starting at first position *)

let rec distance ?(acc = 0) program waypoints =
  match program with
  | [] -> acc
  | next :: rest ->
      let prefix = Seq.take_while (fun c -> c != next) waypoints in
      let prefix_length = 1 + Seq.length prefix in
      distance ~acc:(acc + prefix_length) rest
        (Seq.drop prefix_length waypoints)

let rank = function
  | 'r' -> 0
  | 'v' -> 1
  | 'b' -> 2
  | 'g' -> 3
  | 'y' -> 4
  | _ -> 5

let distance_sorter c1 c2 = Int.compare (rank c1) (rank c2)

let () =
  if Array.length Sys.argv < 2 then
    raise (Invalid_argument "Usage: day02 <input file>")
  else
    let program =
      Common.read_full Sys.argv.(1) |> String.to_seq |> List.of_seq
    in
    let program_sorted = List.sort distance_sorter program in
    Printf.printf "Distance: %d\n" (distance program waypoints);
    Printf.printf "Distance (sorted): %d\n" (distance program_sorted waypoints)
