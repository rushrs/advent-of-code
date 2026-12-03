let counts = Hashtbl.create 16

let rec read_lines () =
  match read_line () with
  | line ->
    let trimmed = String.trim line in
    if trimmed <> "" then begin
      let id = int_of_string trimmed in
      let next_count =
        match Hashtbl.find_opt counts id with
        | None -> 1
        | Some n -> n + 1
      in
      Hashtbl.replace counts id next_count
    end;
    read_lines ()
  | exception End_of_file -> ()

let best3 cmp init_count tbl =
  Hashtbl.fold
    (fun id count (a, b, c) ->
      if cmp count (snd a) then ((id, count), a, b)
      else if cmp count (snd b) then (a, (id, count), b)
      else if cmp count (snd c) then (a, b, (id, count))
      else (a, b, c))
    tbl
    ((0, init_count), (0, init_count), (0, init_count))

let () =
  read_lines ();
  let (top1, top2, top3) = best3 ( > ) 0 counts in
  let (bot1, bot2, bot3) = best3 ( < ) max_int counts in
  Printf.printf "Part 1: %d\n" (fst top1 * fst top2 * fst top3);
  Printf.printf "Part 2: %d\n" (fst bot1 * fst bot2 * fst bot3)
