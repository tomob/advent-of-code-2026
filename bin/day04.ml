open Aoc_2026

let all_colors = [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ]

let reproduces instructions barcode =
  (not (Seq.is_empty instructions))
  && Seq.for_all2
       (fun c1 c2 -> if c2 = '?' then true else c1 = c2)
       (Seq.cycle instructions) barcode

let new_instructions instructions next =
  String.of_seq instructions ^ String.make 1 next |> String.to_seq

let shortest_instructions barcode =
  let queue = Queue.create () in
  Queue.add (Seq.empty, List.of_seq barcode) queue;
  let rec loop () =
    match Queue.take_opt queue with
    | None -> ""
    | Some (instructions, colors_left) ->
        if reproduces instructions barcode then String.of_seq instructions
        else begin
          (match colors_left with
          | [] -> ()
          | '?' :: rest ->
              List.iter
                (fun next ->
                  Queue.add (new_instructions instructions next, rest) queue)
                all_colors
          | next :: rest ->
              Queue.add (new_instructions instructions next, rest) queue);
          loop ()
        end
  in
  loop ()

(* Part 2 *)

let split_by_mod n seq =
  let buckets = Array.make n [] in
  Seq.iteri
    (fun i x ->
      let r = i mod n in
      buckets.(r) <- x :: buckets.(r))
    seq;
  Array.to_list (Array.map List.rev buckets)

let unify l =
  match List.find_opt (fun c -> c != '?') l with
  | None -> (* only ? *) Some (List.hd all_colors)
  | Some c ->
      if List.for_all (fun c1 -> c1 = '?' || c1 = c) l then Some c else None

let rec shortest_instructions2 ?(m = 1) barcode =
  if m > Seq.length barcode then ""
  else
    let chars = split_by_mod m barcode |> List.map unify in
    if List.for_all Option.is_some chars then
      chars |> List.map Option.get |> List.to_seq |> String.of_seq
    else shortest_instructions2 ~m:(m + 1) barcode

let day04 path =
  let codes = Common.read_lines path (fun x -> String.to_seq x) in
  (* part 1: *)
  let sum =
    List.fold_left
      (fun sum barcode ->
        let inst = shortest_instructions barcode in
        sum + String.length inst)
      0 codes
  in
  Printf.printf "Sum of instructions: %d\n" sum;
  (* part 2: *)
  let single = codes |> List.to_seq |> Seq.concat in
  let shortest = shortest_instructions2 single in
  Printf.printf "Shortest: %d\n" (String.length shortest)

let () = Common.runner day04
