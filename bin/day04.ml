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

let day04 path =
  let codes = Common.read_lines path (fun x -> String.to_seq x) in
  let sum =
    List.fold_left
      (fun sum barcode ->
        (* let start = Unix.gettimeofday () in *)
        let inst = shortest_instructions barcode in
        (* let stop = Unix.gettimeofday () in *)
        (* Printf.printf "Instructions length for %s: %s %d (took %fms)\n" *)
        (*   (String.of_seq barcode) inst (String.length inst) *)
        (*   (1000. *. (stop -. start)); *)
        sum + String.length inst)
      0 codes
  in
  Printf.printf "Sum of instructions: %d\n" sum

let () = Common.runner day04
